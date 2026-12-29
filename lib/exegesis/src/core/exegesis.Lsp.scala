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

import java.io as ji

import scala.caps
import scala.collection.mutable as scm

import ambience.*
import anticipation.*
import aperture.*
import contingency.*
import denominative.*
import distillate.*
import fulminate.*
import gossamer.*
import guillotine.*
import hieroglyph.*
import jacinta.*
import obligatory.*
import parasite.*
import prepositional.*
import rudiments.*
import turbulence.*
import vacuous.*
import zephyrine.*
import Lsp.*

object Lsp:
  // Basic geometry. LSP and `Span` are both 0-based, so conversions are direct.

  object Position:
    def from(span: Span): Optional[Position] = span.startLine.let: line =>
      Position(line.n0, span.startColumn.lay(0)(_.n0))

  case class Position(line: Int, character: Int) derives Discernible:
    def span: Span = Span.line(line.z, character.z, 0)

  object Range:
    // Pure and throwing, like the other derivation anchors; see `CompletionItem.decodable`.
    // Encoder anchor: derived once here so use sites share it instead of re-deriving.
    given encodable: Range is Json.Encodable = Json.EncodableDerivation.derived

    given decodable: Range is Json.Decodable =
      given tactic: Tactic[Json.Error] = Tactic.Throw()
      Json.DecodableDerivation.derived

    def from(span: Span): Optional[Range] = span.startLine.let: startLine =>
      val startColumn = span.startColumn.lay(0)(_.n0)
      val endLine = span.endLine.lay(startLine.n0)(_.n0)
      val endColumn = span.endColumn.lay(startColumn)(_.n0)
      Range(Position(startLine.n0, startColumn), Position(endLine, endColumn))

  case class Range(start: Position, end: Position):
    def span: Span =
      Span.area(start.line.z, start.character.z, end.line.z, end.character.z)

  object Location:
    // Pure and throwing, like the other derivation anchors; see `CompletionItem.decodable`.
    // Encoder anchor: derived once here so use sites share it instead of re-deriving.
    given encodable: Location is Json.Encodable = Json.EncodableDerivation.derived

    given decodable: Location is Json.Decodable =
      given tactic: Tactic[Json.Error] = Tactic.Throw()
      Json.DecodableDerivation.derived

  case class Location(uri: Text, range: Range) extends Target:
    def location: Location = this

  object LocationLink:
    // Pure and throwing, like the other derivation anchors; see `CompletionItem.decodable`.
    // Encoder anchor: derived once here so use sites share it instead of re-deriving.
    given encodable: LocationLink is Json.Encodable = Json.EncodableDerivation.derived

    given decodable: LocationLink is Json.Decodable =
      given tactic: Tactic[Json.Error] = Tactic.Throw()
      Json.DecodableDerivation.derived

  // A place with the extent of what was asked about (`originSelectionRange`), the whole of the
  // target (`targetRange`), and the name within it which an editor is to reveal
  // (`targetSelectionRange`).
  case class LocationLink
    ( targetUri:            Text,
      targetRange:          Range,
      targetSelectionRange: Range,
      originSelectionRange: Optional[Range] = Unset )
  extends Target:
    def location: Location = Location(targetUri, targetSelectionRange)

  object Target:
    private case class Probe(targetUri: Optional[Text] = Unset)

    // The targets as locations, if each of them is one; `Unset` if any is a link.
    def locations(targets: List[Target]): Optional[List[Location]] =
      val located: Boolean = targets.all:
        case _: Location => true
        case _           => false

      if located then targets.map(_.location) else Unset

    given encodable: Target is Json.Encodable = Json.Encodable({ () => Morphology.Any }):
      case location: Location => location.in[Json]
      case link: LocationLink => link.in[Json]

    // A link is told from a location by the member only it has.
    given decodable: (tactic: Tactic[Json.Error])
    =>  ( (Target is Json.Decodable)^{tactic} ) =

      Json.Decodable(Morphology.Any): json =>
        if json.as[Probe].targetUri.present then json.as[LocationLink] else json.as[Location]

  // What a navigation request is answered with a list of: a `Location`, or a `LocationLink`,
  // which says more. A handler may give either, since a list of one is a list of these.
  sealed trait Target:
    // The place alone: for a link, its target's name.
    def location: Location

  object Envelope:
    // Pure and throwing, like the other derivation anchors; see `CompletionItem.decodable`.
    // Encoder anchor: derived once here so use sites share it instead of re-deriving.
    given encodable: Envelope is Json.Encodable = Json.EncodableDerivation.derived

    given decodable: Envelope is Json.Decodable =
      given tactic: Tactic[Json.Error] = Tactic.Throw()
      Json.DecodableDerivation.derived

  // Any JSON-RPC message, read only for the two members that decide how it is handled: the method
  // it names — which a response does not — and the id it correlates on, which a notification does
  // not. Both are optional, so every message decodes.
  case class Envelope(method: Optional[Text] = Unset, id: Optional[Json] = Unset)
  derives Discernible

  // Documents

  case class TextDocumentIdentifier(uri: Text)
  case class VersionedTextDocumentIdentifier(uri: Text, version: Int)
  case class TextDocumentItem(uri: Text, languageId: Text, version: Int, text: Text)
  case class TextDocumentContentChangeEvent(range: Optional[Range] = Unset, text: Text)

  // Lifecycle

  case class ClientInfo(name: Text, version: Optional[Text] = Unset)
  case class ServerInfo(name: Text, version: Optional[Text] = Unset)
  case class Folder(uri: Text, name: Text)

  case class CompletionOptions
    ( triggerCharacters: Optional[List[Text]] = Unset, resolveProvider: Optional[Boolean] = Unset )

  case class SignatureHelpOptions(triggerCharacters: Optional[List[Text]] = Unset)
  case class DocumentLinkOptions(resolveProvider: Optional[Boolean] = Unset)
  case class CodeLensOptions(resolveProvider: Optional[Boolean] = Unset)

  case class DocumentOnTypeFormattingOptions
    ( firstTriggerCharacter: Text, moreTriggerCharacter: Optional[List[Text]] = Unset )

  object SemanticTokensOptions:
    private case class Full(delta: Optional[Boolean] = Unset)

    private case class Wire
      ( legend: SemanticTokensLegend,
        range:  Optional[Boolean] = Unset,
        full:   Optional[Json]    = Unset )

    private given wireEncodable: Wire is Json.Encodable = Json.EncodableDerivation.derived

    // `full` is a flag on the wire, or an object which says whether deltas are served.
    given encodable: SemanticTokensOptions is Json.Encodable =
      Json.Encodable({ () => Morphology.Any }): options =>
        val full: Optional[Json] =
          options.delta.lay(options.full.let(_.in[Json])): delta =>
            Full(delta).in[Json]

        Wire(options.legend, options.range, full).in[Json]

    given decodable: (tactic: Tactic[Json.Error])
    =>  ( (SemanticTokensOptions is Json.Decodable)^{tactic} ) =

      Json.Decodable(Morphology.Any): json =>
        val wire = json.as[Wire]

        val delta: Optional[Boolean] = wire.full.let: full =>
          try full.as[Full].delta catch case _: Exception => Unset

        val full: Optional[Boolean] = wire.full.let: full =>
          try full.as[Boolean] catch case _: Exception => true

        SemanticTokensOptions(wire.legend, wire.range, full, delta)

  // `delta` says that `textDocument/semanticTokens/full/delta` is served, which the flag
  // `full` cannot: where it is given, `full` is sent as the object which says so.
  case class SemanticTokensOptions
    ( legend: SemanticTokensLegend,
      range:  Optional[Boolean] = Unset,
      full:   Optional[Boolean] = Unset,
      delta:  Optional[Boolean] = Unset )

  case class DiagnosticOptions
    ( identifier:            Optional[Text] = Unset,
      interFileDependencies: Boolean,
      workspaceDiagnostics:  Boolean )

  case class ExecuteCommandOptions(commands: List[Text])

  // What a server does of document synchronization, said in full: the number alone
  // (`ServerCapabilities#textDocumentSync`) cannot say that saves are wanted.
  case class TextDocumentSyncOptions
    ( openClose:         Optional[Boolean]              = Unset,
      change:            Optional[TextDocumentSyncKind] = Unset,
      willSave:          Optional[Boolean]              = Unset,
      willSaveWaitUntil: Optional[Boolean]              = Unset,
      save:              Optional[SaveOptions]          = Unset )

  case class SaveOptions(includeText: Optional[Boolean] = Unset)
  case class RenameOptions(prepareProvider: Optional[Boolean] = Unset)

  case class CodeActionOptions
    ( codeActionKinds: Optional[List[Text]] = Unset, resolveProvider: Optional[Boolean] = Unset )

  case class InlayHintOptions(resolveProvider: Optional[Boolean] = Unset)
  case class WorkspaceSymbolOptions(resolveProvider: Optional[Boolean] = Unset)

  // The files a file operation is told of: those whose URI has the scheme, if one is given,
  // and matches the glob.
  case class FileOperationPattern(glob: Text, matches: Optional[Text] = Unset)
  case class FileOperationFilter(pattern: FileOperationPattern, scheme: Optional[Text] = Unset)
  case class FileOperationRegistrationOptions(filters: List[FileOperationFilter])

  case class FileOperationOptions
    ( didCreate:  Optional[FileOperationRegistrationOptions] = Unset,
      willCreate: Optional[FileOperationRegistrationOptions] = Unset,
      didRename:  Optional[FileOperationRegistrationOptions] = Unset,
      willRename: Optional[FileOperationRegistrationOptions] = Unset,
      didDelete:  Optional[FileOperationRegistrationOptions] = Unset,
      willDelete: Optional[FileOperationRegistrationOptions] = Unset )

  case class WorkspaceFoldersServerCapabilities
    ( supported: Optional[Boolean] = Unset, changeNotifications: Optional[Boolean] = Unset )

  case class WorkspaceServerCapabilities
    ( workspaceFolders: Optional[WorkspaceFoldersServerCapabilities] = Unset,
      fileOperations:   Optional[FileOperationOptions]               = Unset )

  object ServerCapabilities:
    // The capabilities as they are on the wire, where each of five is a boolean (or, for
    // synchronization, a number) or an object of options.
    private case class Wire
      ( textDocumentSync:                 Optional[Json]                            = Unset,
        completionProvider:               Optional[CompletionOptions]               = Unset,
        hoverProvider:                    Optional[Boolean]                         = Unset,
        definitionProvider:               Optional[Boolean]                         = Unset,
        referencesProvider:               Optional[Boolean]                         = Unset,
        documentSymbolProvider:           Optional[Boolean]                         = Unset,
        documentFormattingProvider:       Optional[Boolean]                         = Unset,
        renameProvider:                   Optional[Json]                            = Unset,
        codeActionProvider:               Optional[Json]                            = Unset,
        signatureHelpProvider:            Optional[SignatureHelpOptions]            = Unset,
        declarationProvider:              Optional[Boolean]                         = Unset,
        typeDefinitionProvider:           Optional[Boolean]                         = Unset,
        implementationProvider:           Optional[Boolean]                         = Unset,
        documentHighlightProvider:        Optional[Boolean]                         = Unset,
        foldingRangeProvider:             Optional[Boolean]                         = Unset,
        selectionRangeProvider:           Optional[Boolean]                         = Unset,
        colorProvider:                    Optional[Boolean]                         = Unset,
        documentRangeFormattingProvider:  Optional[Boolean]                         = Unset,
        documentLinkProvider:             Optional[DocumentLinkOptions]             = Unset,
        codeLensProvider:                 Optional[CodeLensOptions]                 = Unset,
        documentOnTypeFormattingProvider: Optional[DocumentOnTypeFormattingOptions] = Unset,
        callHierarchyProvider:            Optional[Boolean]                         = Unset,
        typeHierarchyProvider:            Optional[Boolean]                         = Unset,
        semanticTokensProvider:           Optional[SemanticTokensOptions]           = Unset,
        inlayHintProvider:                Optional[Json]                            = Unset,
        inlineValueProvider:              Optional[Boolean]                         = Unset,
        linkedEditingRangeProvider:       Optional[Boolean]                         = Unset,
        monikerProvider:                  Optional[Boolean]                         = Unset,
        diagnosticProvider:               Optional[DiagnosticOptions]               = Unset,
        workspaceSymbolProvider:          Optional[Json]                            = Unset,
        executeCommandProvider:           Optional[ExecuteCommandOptions]           = Unset,
        positionEncoding:                 Optional[Text]                            = Unset,
        workspace:                        Optional[WorkspaceServerCapabilities]     = Unset )

    private given wireEncodable: Wire is Json.Encodable = Json.EncodableDerivation.derived

    // Options, where they are given, are written in place of the flag they say more than.
    given encodable: ServerCapabilities is Json.Encodable =
      Json.Encodable({ () => Morphology.Any }): capabilities =>
        Wire
          (
            textDocumentSync = capabilities.textDocumentSyncOptions.lay(capabilities.textDocumentSync.let(_.in[Json]))(_.in[Json]),
            completionProvider = capabilities.completionProvider,
            hoverProvider = capabilities.hoverProvider,
            definitionProvider = capabilities.definitionProvider,
            referencesProvider = capabilities.referencesProvider,
            documentSymbolProvider = capabilities.documentSymbolProvider,
            documentFormattingProvider = capabilities.documentFormattingProvider,
            renameProvider = capabilities.renameOptions.lay(capabilities.renameProvider.let(_.in[Json]))(_.in[Json]),
            codeActionProvider = capabilities.codeActionOptions.lay(capabilities.codeActionProvider.let(_.in[Json]))(_.in[Json]),
            signatureHelpProvider = capabilities.signatureHelpProvider,
            declarationProvider = capabilities.declarationProvider,
            typeDefinitionProvider = capabilities.typeDefinitionProvider,
            implementationProvider = capabilities.implementationProvider,
            documentHighlightProvider = capabilities.documentHighlightProvider,
            foldingRangeProvider = capabilities.foldingRangeProvider,
            selectionRangeProvider = capabilities.selectionRangeProvider,
            colorProvider = capabilities.colorProvider,
            documentRangeFormattingProvider = capabilities.documentRangeFormattingProvider,
            documentLinkProvider = capabilities.documentLinkProvider,
            codeLensProvider = capabilities.codeLensProvider,
            documentOnTypeFormattingProvider = capabilities.documentOnTypeFormattingProvider,
            callHierarchyProvider = capabilities.callHierarchyProvider,
            typeHierarchyProvider = capabilities.typeHierarchyProvider,
            semanticTokensProvider = capabilities.semanticTokensProvider,
            inlayHintProvider = capabilities.inlayHintOptions.lay(capabilities.inlayHintProvider.let(_.in[Json]))(_.in[Json]),
            inlineValueProvider = capabilities.inlineValueProvider,
            linkedEditingRangeProvider = capabilities.linkedEditingRangeProvider,
            monikerProvider = capabilities.monikerProvider,
            diagnosticProvider = capabilities.diagnosticProvider,
            workspaceSymbolProvider = capabilities.workspaceSymbolOptions.lay(capabilities.workspaceSymbolProvider.let(_.in[Json]))(_.in[Json]),
            executeCommandProvider = capabilities.executeCommandProvider,
            positionEncoding = capabilities.positionEncoding,
            workspace = capabilities.workspace )

        . in[Json]

    // A capability which came as options is read as both: the options, and the flag they
    // imply, so that what asks only whether a server can do a thing need not know which form
    // it used.
    given decodable: (tactic: Tactic[Json.Error])
    =>  ( (ServerCapabilities is Json.Decodable)^{tactic} ) =

      Json.Decodable(Morphology.Any): json =>
        val wire = json.as[Wire]

        def options[options: Decodable in Json](json: Json): Optional[options] =
          try json.as[options] catch case _: Exception => Unset

        val syncOptions: Optional[TextDocumentSyncOptions] =
          wire.textDocumentSync.let(options[TextDocumentSyncOptions](_))

        ServerCapabilities
          (
            textDocumentSync = syncOptions.lay(wire.textDocumentSync.let(_.as[TextDocumentSyncKind]))(_.change),
            completionProvider = wire.completionProvider,
            hoverProvider = wire.hoverProvider,
            definitionProvider = wire.definitionProvider,
            referencesProvider = wire.referencesProvider,
            documentSymbolProvider = wire.documentSymbolProvider,
            documentFormattingProvider = wire.documentFormattingProvider,
            renameProvider = wire.renameProvider.let { json => options[RenameOptions](json).present || json.as[Boolean] },
            codeActionProvider = wire.codeActionProvider.let { json => options[CodeActionOptions](json).present || json.as[Boolean] },
            signatureHelpProvider = wire.signatureHelpProvider,
            declarationProvider = wire.declarationProvider,
            typeDefinitionProvider = wire.typeDefinitionProvider,
            implementationProvider = wire.implementationProvider,
            documentHighlightProvider = wire.documentHighlightProvider,
            foldingRangeProvider = wire.foldingRangeProvider,
            selectionRangeProvider = wire.selectionRangeProvider,
            colorProvider = wire.colorProvider,
            documentRangeFormattingProvider = wire.documentRangeFormattingProvider,
            documentLinkProvider = wire.documentLinkProvider,
            codeLensProvider = wire.codeLensProvider,
            documentOnTypeFormattingProvider = wire.documentOnTypeFormattingProvider,
            callHierarchyProvider = wire.callHierarchyProvider,
            typeHierarchyProvider = wire.typeHierarchyProvider,
            semanticTokensProvider = wire.semanticTokensProvider,
            inlayHintProvider = wire.inlayHintProvider.let { json => options[InlayHintOptions](json).present || json.as[Boolean] },
            inlineValueProvider = wire.inlineValueProvider,
            linkedEditingRangeProvider = wire.linkedEditingRangeProvider,
            monikerProvider = wire.monikerProvider,
            diagnosticProvider = wire.diagnosticProvider,
            workspaceSymbolProvider = wire.workspaceSymbolProvider.let { json => options[WorkspaceSymbolOptions](json).present || json.as[Boolean] },
            executeCommandProvider = wire.executeCommandProvider,
            positionEncoding = wire.positionEncoding,
            workspace = wire.workspace,
            textDocumentSyncOptions = syncOptions,
            renameOptions = wire.renameProvider.let(options[RenameOptions](_)),
            codeActionOptions = wire.codeActionProvider.let(options[CodeActionOptions](_)),
            inlayHintOptions = wire.inlayHintProvider.let(options[InlayHintOptions](_)),
            workspaceSymbolOptions = wire.workspaceSymbolProvider.let(options[WorkspaceSymbolOptions](_)) )

  // Five capabilities have two forms in the protocol: a flag, and options which say more. Each
  // keeps its flag here (`renameProvider`), beside its options (`renameOptions`), which are
  // sent in its place where they are given.
  case class ServerCapabilities
    ( textDocumentSync:                 Optional[TextDocumentSyncKind]            = Unset,
      completionProvider:               Optional[CompletionOptions]               = Unset,
      hoverProvider:                    Optional[Boolean]                         = Unset,
      definitionProvider:               Optional[Boolean]                         = Unset,
      referencesProvider:               Optional[Boolean]                         = Unset,
      documentSymbolProvider:           Optional[Boolean]                         = Unset,
      documentFormattingProvider:       Optional[Boolean]                         = Unset,
      renameProvider:                   Optional[Boolean]                         = Unset,
      codeActionProvider:               Optional[Boolean]                         = Unset,
      signatureHelpProvider:            Optional[SignatureHelpOptions]            = Unset,
      declarationProvider:              Optional[Boolean]                         = Unset,
      typeDefinitionProvider:           Optional[Boolean]                         = Unset,
      implementationProvider:           Optional[Boolean]                         = Unset,
      documentHighlightProvider:        Optional[Boolean]                         = Unset,
      foldingRangeProvider:             Optional[Boolean]                         = Unset,
      selectionRangeProvider:           Optional[Boolean]                         = Unset,
      colorProvider:                    Optional[Boolean]                         = Unset,
      documentRangeFormattingProvider:  Optional[Boolean]                         = Unset,
      documentLinkProvider:             Optional[DocumentLinkOptions]             = Unset,
      codeLensProvider:                 Optional[CodeLensOptions]                 = Unset,
      documentOnTypeFormattingProvider: Optional[DocumentOnTypeFormattingOptions] = Unset,
      callHierarchyProvider:            Optional[Boolean]                         = Unset,
      typeHierarchyProvider:            Optional[Boolean]                         = Unset,
      semanticTokensProvider:           Optional[SemanticTokensOptions]           = Unset,
      inlayHintProvider:                Optional[Boolean]                         = Unset,
      inlineValueProvider:              Optional[Boolean]                         = Unset,
      linkedEditingRangeProvider:       Optional[Boolean]                         = Unset,
      monikerProvider:                  Optional[Boolean]                         = Unset,
      diagnosticProvider:               Optional[DiagnosticOptions]               = Unset,
      workspaceSymbolProvider:          Optional[Boolean]                         = Unset,
      executeCommandProvider:           Optional[ExecuteCommandOptions]           = Unset,
      positionEncoding:                 Optional[Text]                            = Unset,
      workspace:                        Optional[WorkspaceServerCapabilities]     = Unset,
      textDocumentSyncOptions:          Optional[TextDocumentSyncOptions]         = Unset,
      renameOptions:                    Optional[RenameOptions]                   = Unset,
      codeActionOptions:                Optional[CodeActionOptions]               = Unset,
      inlayHintOptions:                 Optional[InlayHintOptions]                = Unset,
      workspaceSymbolOptions:           Optional[WorkspaceSymbolOptions]          = Unset )

  // A capability a server claims after initialization, where its client takes such a claim
  // (`ClientCapabilities#dynamic`): an `id` of the server's choosing, by which it is later
  // withdrawn, the `method` it is for, and that method's options as they would have been in
  // `ServerCapabilities`.
  case class Registration(id: Text, method: Text, registerOptions: Optional[Json] = Unset)
  case class Unregistration(id: Text, method: Text)

  // A setting a server asks its client for: a `section` of the settings, as the client names
  // them, for the resource at `scopeUri`, or for no resource in particular.
  case class ConfigurationItem(scopeUri: Optional[Text] = Unset, section: Optional[Text] = Unset)

  // What a client says of an edit it was asked to apply.
  case class ApplyWorkspaceEditResult
    ( applied:       Boolean,
      failureReason: Optional[Text] = Unset,
      failedChange:  Optional[Int]  = Unset )

  // The progress of work which takes time, as it is reported on a token: its beginning, any
  // number of reports, and its end.
  case class WorkDoneProgressBegin
    ( title:       Text,
      cancellable: Optional[Boolean] = Unset,
      message:     Optional[Text]    = Unset,
      percentage:  Optional[Int]     = Unset,
      kind:        Text              = t"begin" )
  extends WorkDoneProgress

  case class WorkDoneProgressReport
    ( cancellable: Optional[Boolean] = Unset,
      message:     Optional[Text]    = Unset,
      percentage:  Optional[Int]     = Unset,
      kind:        Text              = t"report" )
  extends WorkDoneProgress

  case class WorkDoneProgressEnd(message: Optional[Text] = Unset, kind: Text = t"end")
  extends WorkDoneProgress

  object WorkDoneProgress:
    private case class Probe(kind: Optional[Text] = Unset)

    given encodable: WorkDoneProgress is Json.Encodable =
      Json.Encodable({ () => Morphology.Any }):
        case begin: WorkDoneProgressBegin   => begin.in[Json]
        case report: WorkDoneProgressReport => report.in[Json]
        case end: WorkDoneProgressEnd       => end.in[Json]

    // Each names its `kind`.
    given decodable: (tactic: Tactic[Json.Error])
    =>  ( (WorkDoneProgress is Json.Decodable)^{tactic} ) =

      Json.Decodable(Morphology.Any): json =>
        val kind: Text = json.as[Probe].kind.or(t"")

        if kind == t"begin" then json.as[WorkDoneProgressBegin]
        else if kind == t"end" then json.as[WorkDoneProgressEnd]
        else json.as[WorkDoneProgressReport]

  sealed trait WorkDoneProgress

  // What the client said it can do, at `initialize`: read from the JSON it sent, which is kept
  // as `json`. Each reading is lenient, since a client says only what it chooses to: what is
  // absent, or is not of the form the protocol gives it, is the protocol's default.
  class ClientCapabilities(val json: Json):
    private def at(path: List[Text]): Optional[Json] =
      var found: Optional[Json] = json

      path.each: name =>
        found = found.let { json => safely(json.as[Map[Text, Json]]).let(_.at(name)) }

      found

    private def flag(path: Text*): Boolean = flagAt(path)
    private def flagAt(path: List[Text]): Boolean = at(path).let { json => safely(json.as[Boolean]) }.or(false)

    private def texts(path: Text*): List[Text] =
      at(path).let { json => safely(json.as[List[Text]]) }.or(Nil)

    // The encodings of a position's `character` the client offers, in its order of preference:
    // `utf-16` alone if it names none, which every client must support. Exegesis reads and
    // writes positions as UTF-16.
    def positionEncodings: List[Text] =
      val offered = texts(t"general", t"positionEncodings")
      if offered.nil then List(t"utf-16") else offered

    // Whether the client takes a registration made after initialization for a capability, named
    // as the protocol's path to it under the client's capabilities: `textDocument.rename`,
    // `workspace.didChangeWatchedFiles`.
    def dynamic(capability: Text): Boolean =
      at(capability.cut(t".")).let: json =>
        safely(json.as[Map[Text, Json]]).let(_.at(t"dynamicRegistration"))

      . let { json => safely(json.as[Boolean]) }
      . or(false)

    // The formats of markup the client shows, in its order of preference, in a hover, a
    // completion's documentation and a signature's.
    def hoverFormats: List[Text] = texts(t"textDocument", t"hover", t"contentFormat")

    def completionFormats: List[Text] =
      texts(t"textDocument", t"completion", t"completionItem", t"documentationFormat")

    def signatureFormats: List[Text] =
      texts(t"textDocument", t"signatureHelp", t"signatureInformation", t"documentationFormat")

    // Whether the client takes a `LocationLink` in answer to each navigation. One which does
    // not is to be given `Location`s.
    def definitionLinks: Boolean = flag(t"textDocument", t"definition", t"linkSupport")
    def declarationLinks: Boolean = flag(t"textDocument", t"declaration", t"linkSupport")
    def typeDefinitionLinks: Boolean = flag(t"textDocument", t"typeDefinition", t"linkSupport")
    def implementationLinks: Boolean = flag(t"textDocument", t"implementation", t"linkSupport")

    // Whether the client shows document symbols as a tree. One which does not shows a
    // `DocumentSymbol`'s children nowhere.
    def hierarchicalSymbols: Boolean =
      flag(t"textDocument", t"documentSymbol", t"hierarchicalDocumentSymbolSupport")

    // Whether the client takes `WorkspaceEdit#documentChanges`, and which file operations in
    // them (`create`, `rename`, `delete`).
    def documentChanges: Boolean = flag(t"workspace", t"workspaceEdit", t"documentChanges")

    def resourceOperations: List[Text] =
      texts(t"workspace", t"workspaceEdit", t"resourceOperations")

  object InitializeResult:
    // Pure and throwing, like the other derivation anchors; see `CompletionItem.decodable`.
    // Encoder anchor: derived once here so use sites share it instead of re-deriving.
    given encodable: InitializeResult is Json.Encodable = Json.EncodableDerivation.derived

    given decodable: InitializeResult is Json.Decodable =
      given tactic: Tactic[Json.Error] = Tactic.Throw()
      Json.DecodableDerivation.derived

  case class InitializeResult
    ( capabilities: ServerCapabilities, serverInfo: Optional[ServerInfo] = Unset )

  // Language features

  case class MarkupContent(kind: Text = t"markdown", value: Text)

  case class CompletionContext(triggerKind: Int, triggerCharacter: Optional[Text] = Unset)

  object CompletionItem:
    // Encoder anchor: derived once here so use sites share it instead of re-deriving.
    given encodable: CompletionItem is Json.Encodable = Json.EncodableDerivation.derived

    given decodable: CompletionItem is Json.Decodable =
      // A pure, throwing instance: the derivation runs under one local throwing tactic (a
      // local `given`, not the polymorphic `strategies.throwUnsafely`, whose per-summon mint
      // inside the derivation's field thunks cannot flow into their capture roots), and a
      // decode failure surfaces as a `Json.Error` handled at the transport. Sealed pure so the
      // instance can live in this object: a tracked field would make the object a capability.
      given tactic: Tactic[Json.Error] = Tactic.Throw()
      Json.DecodableDerivation.derived

  case class CompletionItem
    ( label:         Text,
      kind:          Optional[CompletionItemKind] = Unset,
      detail:        Optional[Text]               = Unset,
      documentation: Optional[MarkupContent]      = Unset,
      insertText:    Optional[Text]               = Unset,
      data:          Optional[Json]               = Unset,
      textEdit:            Optional[TextEdit]                   = Unset,
      additionalTextEdits: Optional[List[TextEdit]]             = Unset,
      sortText:            Optional[Text]                       = Unset,
      filterText:          Optional[Text]                       = Unset,
      insertTextFormat:    Optional[InsertTextFormat]           = Unset,
      labelDetails:        Optional[CompletionItemLabelDetails] = Unset,
      tags:                Optional[List[CompletionItemTag]]    = Unset )

  // What is shown beside a completion's label: `detail` directly after it, as a signature is,
  // and `description` apart from it, as the name of a package is.
  case class CompletionItemLabelDetails
    ( detail: Optional[Text] = Unset, description: Optional[Text] = Unset )

  object InsertTextFormat:
    given encodable: InsertTextFormat is Json.Encodable =
      Json.Encodable({ () => Morphology.Whole }): value => (value.ordinal + 1).in[Json]

    // Captures the caller's tactic, which a malformed wire integer raises through.
    given decodable: (tactic: Tactic[Json.Error])
    =>  ( (InsertTextFormat is Json.Decodable)^{tactic} ) =

      Json.Decodable(Morphology.Whole): json => InsertTextFormat.fromOrdinal(json.as[Int] - 1)

  // Whether a completion's text is inserted as it is, or is a snippet with tab stops.
  enum InsertTextFormat derives Discernible:
    case PlainText, Snippet

  object CompletionItemTag:
    given encodable: CompletionItemTag is Json.Encodable =
      Json.Encodable({ () => Morphology.Whole }): value => (value.ordinal + 1).in[Json]

    // Captures the caller's tactic, which a malformed wire integer raises through.
    given decodable: (tactic: Tactic[Json.Error])
    =>  ( (CompletionItemTag is Json.Decodable)^{tactic} ) =

      Json.Decodable(Morphology.Whole): json => CompletionItemTag.fromOrdinal(json.as[Int] - 1)

  // What an editor is to show of a completion beyond its kind: only that it is deprecated.
  enum CompletionItemTag derives Discernible:
    case Deprecated

  object CompletionList:
    // Pure and throwing, like the other derivation anchors; see `CompletionItem.decodable`.
    // Encoder anchor: derived once here so use sites share it instead of re-deriving.
    given encodable: CompletionList is Json.Encodable = Json.EncodableDerivation.derived

    given decodable: CompletionList is Json.Decodable =
      given tactic: Tactic[Json.Error] = Tactic.Throw()
      Json.DecodableDerivation.derived

  case class CompletionList(isIncomplete: Boolean = false, items: List[CompletionItem] = Nil)

  object Hover:
    // Pure and throwing, like the other derivation anchors; see `CompletionItem.decodable`.
    // Encoder anchor: derived once here so use sites share it instead of re-deriving.
    given encodable: Hover is Json.Encodable = Json.EncodableDerivation.derived

    given decodable: Hover is Json.Decodable =
      given tactic: Tactic[Json.Error] = Tactic.Throw()
      Json.DecodableDerivation.derived

  case class Hover(contents: MarkupContent, range: Optional[Range] = Unset)

  case class ReferenceContext(includeDeclaration: Boolean)

  object DocumentSymbol:
    // Pure and throwing, like the other derivation anchors; see `CompletionItem.decodable`.
    // Encoder anchor: derived once here so use sites share it instead of re-deriving.
    given encodable: DocumentSymbol is Json.Encodable = Json.EncodableDerivation.derived

    given decodable: DocumentSymbol is Json.Decodable =
      given tactic: Tactic[Json.Error] = Tactic.Throw()
      Json.DecodableDerivation.derived

  case class DocumentSymbol
    ( name:           Text,
      kind:           SymbolKind,
      range:          Range,
      selectionRange: Range,
      detail:         Optional[Text]                 = Unset,
      children:       Optional[List[DocumentSymbol]] = Unset )

  case class FormattingOptions(tabSize: Int, insertSpaces: Boolean)
  object TextEdit:
    // Pure and throwing, like the other derivation anchors; see `CompletionItem.decodable`.
    // Encoder anchor: derived once here so use sites share it instead of re-deriving.
    given encodable: TextEdit is Json.Encodable = Json.EncodableDerivation.derived

    given decodable: TextEdit is Json.Decodable =
      given tactic: Tactic[Json.Error] = Tactic.Throw()
      Json.DecodableDerivation.derived

  case class TextEdit(range: Range, newText: Text)

  object WorkspaceEdit:
    // Encoder anchor: derived once here so use sites share it instead of re-deriving.
    given encodable: WorkspaceEdit is Json.Encodable = Json.EncodableDerivation.derived

    given decodable: WorkspaceEdit is Json.Decodable =
      // A pure, throwing instance: the derivation runs under one local throwing tactic (a
      // local `given`, not the polymorphic `strategies.throwUnsafely`, whose per-summon mint
      // inside the derivation's field thunks cannot flow into their capture roots), and a
      // decode failure surfaces as a `Json.Error` handled at the transport. Sealed pure so the
      // instance can live in this object: a tracked field would make the object a capability.
      given tactic: Tactic[Json.Error] = Tactic.Throw()
      Json.DecodableDerivation.derived

  case class WorkspaceEdit
    ( changes:         Optional[Map[Text, List[TextEdit]]] = Unset,
      documentChanges: Optional[List[DocumentChange]]      = Unset )

  object OptionalVersionedTextDocumentIdentifier:
    private case class Wire(uri: Text, version: Optional[Int] = Unset)

    // Written with a `null` for a version which is not known: the protocol has the member
    // present, and an editor refuses the edit of a document whose identifier lacks it.
    given encodable: OptionalVersionedTextDocumentIdentifier is Json.Encodable =
      Json.Encodable({ () => Morphology.Any }): identifier =>
        val version: Json =
          identifier.version.lay(Json.ast(Json.Ast(Json.JsonNull)))(_.in[Json])

        Map(t"uri" -> identifier.uri.in[Json], t"version" -> version).in[Json]

    given decodable: (tactic: Tactic[Json.Error])
    =>  ( (OptionalVersionedTextDocumentIdentifier is Json.Decodable)^{tactic} ) =

      Json.Decodable(Morphology.Any): json =>
        val wire = json.as[Wire]
        OptionalVersionedTextDocumentIdentifier(wire.uri, wire.version)

  // A document, and the version an edit of it was computed against: an editor whose copy has
  // moved on refuses the edit and does not misapply it. `Unset` is a document which is not
  // open, whose text on disk is what is edited.
  case class OptionalVersionedTextDocumentIdentifier(uri: Text, version: Optional[Int] = Unset)

  case class TextDocumentEdit
    ( textDocument: OptionalVersionedTextDocumentIdentifier, edits: List[TextEdit] )
  extends DocumentChange

  case class CreateFileOptions
    ( overwrite: Optional[Boolean] = Unset, ignoreIfExists: Optional[Boolean] = Unset )

  case class CreateFile
    ( uri: Text, options: Optional[CreateFileOptions] = Unset, kind: Text = t"create" )
  extends DocumentChange

  case class RenameFile
    ( oldUri:  Text,
      newUri:  Text,
      options: Optional[CreateFileOptions] = Unset,
      kind:    Text                        = t"rename" )
  extends DocumentChange

  case class DeleteFileOptions
    ( recursive: Optional[Boolean] = Unset, ignoreIfNotExists: Optional[Boolean] = Unset )

  case class DeleteFile
    ( uri: Text, options: Optional[DeleteFileOptions] = Unset, kind: Text = t"delete" )
  extends DocumentChange

  object DocumentChange:
    private case class Probe(kind: Optional[Text] = Unset)

    given encodable: DocumentChange is Json.Encodable =
      Json.Encodable({ () => Morphology.Any }):
        case edit: TextDocumentEdit => edit.in[Json]
        case create: CreateFile     => create.in[Json]
        case rename: RenameFile     => rename.in[Json]
        case delete: DeleteFile     => delete.in[Json]

    // A file operation names its `kind`; an edit of a document has none.
    given decodable: (tactic: Tactic[Json.Error])
    =>  ( (DocumentChange is Json.Decodable)^{tactic} ) =

      Json.Decodable(Morphology.Any): json =>
        val kind: Text = json.as[Probe].kind.or(t"")

        if kind == t"create" then json.as[CreateFile]
        else if kind == t"rename" then json.as[RenameFile]
        else if kind == t"delete" then json.as[DeleteFile]
        else json.as[TextDocumentEdit]

  // One step of a `WorkspaceEdit#documentChanges`: the edits of one document, with its
  // version, or a file made, renamed or deleted. They are applied in the order given.
  sealed trait DocumentChange

  case class CodeActionContext
    ( diagnostics: List[Diagnostic]                = Nil,
      only:        Optional[List[Text]]            = Unset,
      triggerKind: Optional[CodeActionTriggerKind] = Unset )

  object CodeActionTriggerKind:
    given encodable: CodeActionTriggerKind is Json.Encodable =
      Json.Encodable({ () => Morphology.Whole }): value => (value.ordinal + 1).in[Json]

    // Captures the caller's tactic, which a malformed wire integer raises through.
    given decodable: (tactic: Tactic[Json.Error])
    =>  ( (CodeActionTriggerKind is Json.Decodable)^{tactic} ) =

      Json.Decodable(Morphology.Whole): json => CodeActionTriggerKind.fromOrdinal(json.as[Int] - 1)

  // Whether the user asked for code actions, or the editor did of its own accord.
  enum CodeActionTriggerKind derives Discernible:
    case Invoked, Automatic


  object CodeAction:
    // Encoder anchor: derived once here so use sites share it instead of re-deriving.
    given encodable: CodeAction is Json.Encodable = Json.EncodableDerivation.derived

    given decodable: CodeAction is Json.Decodable =
      // A pure, throwing instance: the derivation runs under one local throwing tactic (a
      // local `given`, not the polymorphic `strategies.throwUnsafely`, whose per-summon mint
      // inside the derivation's field thunks cannot flow into their capture roots), and a
      // decode failure surfaces as a `Json.Error` handled at the transport. Sealed pure so the
      // instance can live in this object: a tracked field would make the object a capability.
      given tactic: Tactic[Json.Error] = Tactic.Throw()
      Json.DecodableDerivation.derived

  case class CodeAction
    ( title:       Text,
      kind:        Optional[Text]             = Unset,
      edit:        Optional[WorkspaceEdit]    = Unset,
      data:        Optional[Json]             = Unset,
      command:     Optional[Command]          = Unset,
      diagnostics: Optional[List[Diagnostic]] = Unset,
      isPreferred: Optional[Boolean]          = Unset )

  object ParameterInformation:
    private case class Wire(label: Json, documentation: Optional[MarkupContent] = Unset)
    private given wireEncodable: Wire is Json.Encodable = Json.EncodableDerivation.derived

    // On the wire a label is the parameter's text, or the pair of offsets which mark it within
    // its signature's label.
    given encodable: ParameterInformation is Json.Encodable =
      Json.Encodable({ () => Morphology.Any }): parameter =>
        val label: Json = parameter.offsets.lay(parameter.label.in[Json]): (start, end) =>
          val pair: List[Int] = List(start, end)
          pair.in[Json]

        Wire(label, parameter.documentation).in[Json]

    given decodable: (tactic: Tactic[Json.Error])
    =>  ( (ParameterInformation is Json.Decodable)^{tactic} ) =

      Json.Decodable(Morphology.Any): json =>
        val wire = json.as[Wire]

        val offsets: Optional[(Int, Int)] =
          try wire.label.as[List[Int]] match
            case start :: end :: Nil => (start, end)
            case _                   => Unset
          catch case _: Exception => Unset

        val label: Text = if offsets.present then t"" else wire.label.as[Text]
        ParameterInformation(label, wire.documentation, offsets)

  // One parameter of a signature. `offsets`, where given, are sent in place of the label: the
  // start and end, in UTF-16 code units of the signature's label, of the parameter within it,
  // which marks it without an editor having to find the text.
  case class ParameterInformation
    ( label:         Text,
      documentation: Optional[MarkupContent] = Unset,
      offsets:       Optional[(Int, Int)]    = Unset )

  case class SignatureInformation
    ( label:         Text,
      documentation: Optional[MarkupContent]              = Unset,
      parameters:    Optional[List[ParameterInformation]] = Unset )

  object SignatureHelp:
    // Pure and throwing, like the other derivation anchors; see `CompletionItem.decodable`.
    // Encoder anchor: derived once here so use sites share it instead of re-deriving.
    given encodable: SignatureHelp is Json.Encodable = Json.EncodableDerivation.derived

    given decodable: SignatureHelp is Json.Decodable =
      given tactic: Tactic[Json.Error] = Tactic.Throw()
      Json.DecodableDerivation.derived

  case class SignatureHelp
    ( signatures:      List[SignatureInformation] = Nil,
      activeSignature: Optional[Int]              = Unset,
      activeParameter: Optional[Int]              = Unset )

  // Highlights, folding and selection

  object DocumentHighlight:
    // Pure and throwing, like the other derivation anchors; see `CompletionItem.decodable`.
    // Encoder anchor: derived once here so use sites share it instead of re-deriving.
    given encodable: DocumentHighlight is Json.Encodable = Json.EncodableDerivation.derived

    given decodable: DocumentHighlight is Json.Decodable =
      given tactic: Tactic[Json.Error] = Tactic.Throw()
      Json.DecodableDerivation.derived

  case class DocumentHighlight(range: Range, kind: Optional[DocumentHighlightKind] = Unset)

  object FoldingRange:
    // Pure and throwing, like the other derivation anchors; see `CompletionItem.decodable`.
    // Encoder anchor: derived once here so use sites share it instead of re-deriving.
    given encodable: FoldingRange is Json.Encodable = Json.EncodableDerivation.derived

    given decodable: FoldingRange is Json.Decodable =
      given tactic: Tactic[Json.Error] = Tactic.Throw()
      Json.DecodableDerivation.derived

  case class FoldingRange
    ( startLine:      Int,
      startCharacter: Optional[Int]  = Unset,
      endLine:        Int,
      endCharacter:   Optional[Int]  = Unset,
      kind:           Optional[Text] = Unset,
      collapsedText:  Optional[Text] = Unset )

  object SelectionRange:
    // Pure and throwing, like the other derivation anchors; see `CompletionItem.decodable`.
    // Encoder anchor: derived once here so use sites share it instead of re-deriving.
    given encodable: SelectionRange is Json.Encodable = Json.EncodableDerivation.derived

    given decodable: SelectionRange is Json.Decodable =
      given tactic: Tactic[Json.Error] = Tactic.Throw()
      Json.DecodableDerivation.derived

  case class SelectionRange(range: Range, parent: Optional[SelectionRange] = Unset)

  // Links, lenses and commands

  // `arguments` is an arbitrary JSON array (`LSPAny[]`), kept as raw `Json`.
  case class Command
    ( title: Text, command: Text, arguments: Optional[Json] = Unset )

  object CodeLens:
    // Encoder anchor: derived once here so use sites share it instead of re-deriving.
    given encodable: CodeLens is Json.Encodable = Json.EncodableDerivation.derived

    given decodable: CodeLens is Json.Decodable =
      // A pure, throwing instance: the derivation runs under one local throwing tactic (a
      // local `given`, not the polymorphic `strategies.throwUnsafely`, whose per-summon mint
      // inside the derivation's field thunks cannot flow into their capture roots), and a
      // decode failure surfaces as a `Json.Error` handled at the transport. Sealed pure so the
      // instance can live in this object: a tracked field would make the object a capability.
      given tactic: Tactic[Json.Error] = Tactic.Throw()
      Json.DecodableDerivation.derived

  case class CodeLens
    ( range: Range, command: Optional[Command] = Unset, data: Optional[Json] = Unset )

  object DocumentLink:
    // Encoder anchor: derived once here so use sites share it instead of re-deriving.
    given encodable: DocumentLink is Json.Encodable = Json.EncodableDerivation.derived

    given decodable: DocumentLink is Json.Decodable =
      // A pure, throwing instance: the derivation runs under one local throwing tactic (a
      // local `given`, not the polymorphic `strategies.throwUnsafely`, whose per-summon mint
      // inside the derivation's field thunks cannot flow into their capture roots), and a
      // decode failure surfaces as a `Json.Error` handled at the transport. Sealed pure so the
      // instance can live in this object: a tracked field would make the object a capability.
      given tactic: Tactic[Json.Error] = Tactic.Throw()
      Json.DecodableDerivation.derived

  case class DocumentLink
    ( range:   Range,
      target:  Optional[Text] = Unset,
      tooltip: Optional[Text] = Unset,
      data:    Optional[Json] = Unset )

  // Colors

  case class Color(red: Double, green: Double, blue: Double, alpha: Double)
  object ColorInformation:
    // Pure and throwing, like the other derivation anchors; see `CompletionItem.decodable`.
    // Encoder anchor: derived once here so use sites share it instead of re-deriving.
    given encodable: ColorInformation is Json.Encodable = Json.EncodableDerivation.derived

    given decodable: ColorInformation is Json.Decodable =
      given tactic: Tactic[Json.Error] = Tactic.Throw()
      Json.DecodableDerivation.derived

  case class ColorInformation(range: Range, color: Color)

  object ColorPresentation:
    // Pure and throwing, like the other derivation anchors; see `CompletionItem.decodable`.
    // Encoder anchor: derived once here so use sites share it instead of re-deriving.
    given encodable: ColorPresentation is Json.Encodable = Json.EncodableDerivation.derived

    given decodable: ColorPresentation is Json.Decodable =
      given tactic: Tactic[Json.Error] = Tactic.Throw()
      Json.DecodableDerivation.derived

  case class ColorPresentation
    ( label:               Text,
      textEdit:            Optional[TextEdit]       = Unset,
      additionalTextEdits: Optional[List[TextEdit]] = Unset )

  // Call and type hierarchies

  object CallHierarchyItem:
    // Encoder anchor: derived once here so use sites share it instead of re-deriving.
    given encodable: CallHierarchyItem is Json.Encodable = Json.EncodableDerivation.derived

    given decodable: CallHierarchyItem is Json.Decodable =
      // A pure, throwing instance: the derivation runs under one local throwing tactic (a
      // local `given`, not the polymorphic `strategies.throwUnsafely`, whose per-summon mint
      // inside the derivation's field thunks cannot flow into their capture roots), and a
      // decode failure surfaces as a `Json.Error` handled at the transport. Sealed pure so the
      // instance can live in this object: a tracked field would make the object a capability.
      given tactic: Tactic[Json.Error] = Tactic.Throw()
      Json.DecodableDerivation.derived

  case class CallHierarchyItem
    ( name:           Text,
      kind:           SymbolKind,
      tags:           Optional[List[SymbolTag]] = Unset,
      detail:         Optional[Text]            = Unset,
      uri:            Text,
      range:          Range,
      selectionRange: Range,
      data:           Optional[Json]            = Unset )

  object CallHierarchyIncomingCall:
    // Pure and throwing, like the other derivation anchors; see `CompletionItem.decodable`.
    // Encoder anchor: derived once here so use sites share it instead of re-deriving.
    given encodable: CallHierarchyIncomingCall is Json.Encodable = Json.EncodableDerivation.derived

    given decodable: CallHierarchyIncomingCall is Json.Decodable =
      given tactic: Tactic[Json.Error] = Tactic.Throw()
      Json.DecodableDerivation.derived

  case class CallHierarchyIncomingCall(from: CallHierarchyItem, fromRanges: List[Range])
  object CallHierarchyOutgoingCall:
    // Pure and throwing, like the other derivation anchors; see `CompletionItem.decodable`.
    // Encoder anchor: derived once here so use sites share it instead of re-deriving.
    given encodable: CallHierarchyOutgoingCall is Json.Encodable = Json.EncodableDerivation.derived

    given decodable: CallHierarchyOutgoingCall is Json.Decodable =
      given tactic: Tactic[Json.Error] = Tactic.Throw()
      Json.DecodableDerivation.derived

  case class CallHierarchyOutgoingCall(to: CallHierarchyItem, fromRanges: List[Range])

  object TypeHierarchyItem:
    // Encoder anchor: derived once here so use sites share it instead of re-deriving.
    given encodable: TypeHierarchyItem is Json.Encodable = Json.EncodableDerivation.derived

    given decodable: TypeHierarchyItem is Json.Decodable =
      // A pure, throwing instance: the derivation runs under one local throwing tactic (a
      // local `given`, not the polymorphic `strategies.throwUnsafely`, whose per-summon mint
      // inside the derivation's field thunks cannot flow into their capture roots), and a
      // decode failure surfaces as a `Json.Error` handled at the transport. Sealed pure so the
      // instance can live in this object: a tracked field would make the object a capability.
      given tactic: Tactic[Json.Error] = Tactic.Throw()
      Json.DecodableDerivation.derived

  case class TypeHierarchyItem
    ( name:           Text,
      kind:           SymbolKind,
      tags:           Optional[List[SymbolTag]] = Unset,
      detail:         Optional[Text]            = Unset,
      uri:            Text,
      range:          Range,
      selectionRange: Range,
      data:           Optional[Json]            = Unset )

  // Semantic tokens

  case class SemanticTokensLegend(tokenTypes: List[Text], tokenModifiers: List[Text])
  object SemanticTokens:
    // Pure and throwing, like the other derivation anchors; see `CompletionItem.decodable`.
    // Encoder anchor: derived once here so use sites share it instead of re-deriving.
    given encodable: SemanticTokens is Json.Encodable = Json.EncodableDerivation.derived

    given decodable: SemanticTokens is Json.Decodable =
      given tactic: Tactic[Json.Error] = Tactic.Throw()
      Json.DecodableDerivation.derived

  case class SemanticTokens(resultId: Optional[Text] = Unset, data: List[Int] = Nil)
  case class SemanticTokensEdit(start: Int, deleteCount: Int, data: Optional[List[Int]] = Unset)

  object SemanticTokensDelta:
    // Pure and throwing, like the other derivation anchors; see `CompletionItem.decodable`.
    // Encoder anchor: derived once here so use sites share it instead of re-deriving.
    given encodable: SemanticTokensDelta is Json.Encodable = Json.EncodableDerivation.derived

    given decodable: SemanticTokensDelta is Json.Decodable =
      given tactic: Tactic[Json.Error] = Tactic.Throw()
      Json.DecodableDerivation.derived

  case class SemanticTokensDelta
    ( resultId: Optional[Text] = Unset, edits: List[SemanticTokensEdit] = Nil )

  // Inlay hints, inline values, linked editing and monikers

  // One part of an inlay hint's label: text which may have a tooltip of its own, a place to go
  // to (a type's definition, for a hint which shows a type), or a command to run.
  case class InlayHintLabelPart
    ( value:    Text,
      tooltip:  Optional[Text]     = Unset,
      location: Optional[Location] = Unset,
      command:  Optional[Command]  = Unset )

  object InlayHint:
    // The hint as it is on the wire, where `label` is a string or an array of parts.
    private case class Wire
      ( position:     Position,
        label:        Json,
        kind:         Optional[InlayHintKind] = Unset,
        tooltip:      Optional[Text]          = Unset,
        paddingLeft:  Optional[Boolean]       = Unset,
        paddingRight: Optional[Boolean]       = Unset,
        data:         Optional[Json]          = Unset )

    private given wireEncodable: Wire is Json.Encodable = Json.EncodableDerivation.derived

    given encodable: InlayHint is Json.Encodable =
      Json.Encodable({ () => Morphology.Any }): hint =>
        val label: Json = hint.parts.lay(hint.label.in[Json])(_.in[Json])

        Wire
          ( hint.position,
            label,
            hint.kind,
            hint.tooltip,
            hint.paddingLeft,
            hint.paddingRight,
            hint.data )

        . in[Json]

    // A pure, throwing instance, as the derived anchors are. A label which came as parts is
    // read as both: the parts, and the text they make together.
    given decodable: (tactic: Tactic[Json.Error])
    =>  ( (InlayHint is Json.Decodable)^{tactic} ) =

      Json.Decodable(Morphology.Any): json =>
        val wire = json.as[Wire]

        val parts: Optional[List[InlayHintLabelPart]] =
          try wire.label.as[List[InlayHintLabelPart]] catch case _: Exception => Unset

        val label: Text = parts.lay(wire.label.as[Text])(_.map(_.value).join)

        InlayHint
          ( wire.position,
            label,
            wire.kind,
            wire.tooltip,
            wire.paddingLeft,
            wire.paddingRight,
            wire.data,
            parts )

  // `parts`, where given, are sent as the label in place of `label`: a hint whose label is
  // made of parts can link each to a place, as the type in a type hint to its definition.
  case class InlayHint
    ( position:     Position,
      label:        Text,
      kind:         Optional[InlayHintKind]            = Unset,
      tooltip:      Optional[Text]                     = Unset,
      paddingLeft:  Optional[Boolean]                  = Unset,
      paddingRight: Optional[Boolean]                  = Unset,
      data:         Optional[Json]                     = Unset,
      parts:        Optional[List[InlayHintLabelPart]] = Unset )

  object InlineValueContext:
    // Encoder anchor: derived once here so use sites share it instead of re-deriving.
    given encodable: InlineValueContext is Json.Encodable = Json.EncodableDerivation.derived

    given decodable: InlineValueContext is Json.Decodable =
      // A pure, throwing instance: the derivation runs under one local throwing tactic (a
      // local `given`, not the polymorphic `strategies.throwUnsafely`, whose per-summon mint
      // inside the derivation's field thunks cannot flow into their capture roots), and a
      // decode failure surfaces as a `Json.Error` handled at the transport. Sealed pure so the
      // instance can live in this object: a tracked field would make the object a capability.
      given tactic: Tactic[Json.Error] = Tactic.Throw()
      Json.DecodableDerivation.derived

  case class InlineValueContext(frameId: Int, stoppedLocation: Range)
  object InlineValueText:
    // Pure and throwing, like the other derivation anchors; see `CompletionItem.decodable`.
    // Encoder anchor: derived once here so use sites share it instead of re-deriving.
    given encodable: InlineValueText is Json.Encodable = Json.EncodableDerivation.derived

    given decodable: InlineValueText is Json.Decodable =
      given tactic: Tactic[Json.Error] = Tactic.Throw()
      Json.DecodableDerivation.derived

  case class InlineValueText(range: Range, text: Text) extends InlineValue

  // A variable whose value a debugger is to look up and show at `range`: by the name given,
  // or by the text of the range if none is.
  case class InlineValueVariableLookup
    ( range: Range, variableName: Optional[Text] = Unset, caseSensitiveLookup: Boolean = true )
  extends InlineValue

  // An expression a debugger is to evaluate and show at `range`: the one given, or the text
  // of the range if none is.
  case class InlineValueEvaluatableExpression(range: Range, expression: Optional[Text] = Unset)
  extends InlineValue

  object InlineValue:
    private case class Probe
      ( text: Optional[Text] = Unset, caseSensitiveLookup: Optional[Boolean] = Unset )

    given encodable: InlineValue is Json.Encodable = Json.Encodable({ () => Morphology.Any }):
      case text: InlineValueText                         => text.in[Json]
      case lookup: InlineValueVariableLookup             => lookup.in[Json]
      case expression: InlineValueEvaluatableExpression => expression.in[Json]

    // Each is told by a member only it has; an expression is what has neither.
    given decodable: (tactic: Tactic[Json.Error])
    =>  ( (InlineValue is Json.Decodable)^{tactic} ) =

      Json.Decodable(Morphology.Any): json =>
        val probe = json.as[Probe]

        if probe.text.present then json.as[InlineValueText]
        else if probe.caseSensitiveLookup.present then json.as[InlineValueVariableLookup]
        else json.as[InlineValueEvaluatableExpression]

  // What an `inlineValues` handler gives a list of: a text to show as it is, a variable for a
  // debugger to look up, or an expression for it to evaluate.
  sealed trait InlineValue

  object LinkedEditingRanges:
    // Pure and throwing, like the other derivation anchors; see `CompletionItem.decodable`.
    // Encoder anchor: derived once here so use sites share it instead of re-deriving.
    given encodable: LinkedEditingRanges is Json.Encodable = Json.EncodableDerivation.derived

    given decodable: LinkedEditingRanges is Json.Decodable =
      given tactic: Tactic[Json.Error] = Tactic.Throw()
      Json.DecodableDerivation.derived

  case class LinkedEditingRanges(ranges: List[Range], wordPattern: Optional[Text] = Unset)
  object Moniker:
    // Pure and throwing, like the other derivation anchors; see `CompletionItem.decodable`.
    // Encoder anchor: derived once here so use sites share it instead of re-deriving.
    given encodable: Moniker is Json.Encodable = Json.EncodableDerivation.derived

    given decodable: Moniker is Json.Decodable =
      given tactic: Tactic[Json.Error] = Tactic.Throw()
      Json.DecodableDerivation.derived

  case class Moniker(scheme: Text, identifier: Text, unique: Text, kind: Optional[Text] = Unset)

  // Pull diagnostics

  object DocumentDiagnosticReport:
    // Pure and throwing, like the other derivation anchors; see `CompletionItem.decodable`.
    // Encoder anchor: derived once here so use sites share it instead of re-deriving.
    given encodable: DocumentDiagnosticReport is Json.Encodable = Json.EncodableDerivation.derived

    given decodable: DocumentDiagnosticReport is Json.Decodable =
      given tactic: Tactic[Json.Error] = Tactic.Throw()
      Json.DecodableDerivation.derived

  case class DocumentDiagnosticReport
    ( kind:             Text                                          = t"full",
      resultId:         Optional[Text]                                = Unset,
      items:            List[Diagnostic]                              = Nil,
      relatedDocuments: Optional[Map[Text, DocumentDiagnosticReport]] = Unset )

  // The result a client was last given for a document, which it sends back so that a server
  // may answer that nothing has changed.
  case class PreviousResultId(uri: Text, value: Text)

  // One document's diagnostics in a `workspace/diagnostic` answer. `kind` is `full`, with
  // `items`, or `unchanged`, with the `resultId` the client already has.
  case class WorkspaceDocumentDiagnosticReport
    ( uri:      Text,
      version:  Optional[Int]    = Unset,
      kind:     Text             = t"full",
      resultId: Optional[Text]   = Unset,
      items:    List[Diagnostic] = Nil )

  object WorkspaceDiagnosticReport:
    // Pure and throwing, like the other derivation anchors; see `CompletionItem.decodable`.
    // Encoder anchor: derived once here so use sites share it instead of re-deriving.
    given encodable: WorkspaceDiagnosticReport is Json.Encodable = Json.EncodableDerivation.derived

    given decodable: WorkspaceDiagnosticReport is Json.Decodable =
      given tactic: Tactic[Json.Error] = Tactic.Throw()
      Json.DecodableDerivation.derived

  case class WorkspaceDiagnosticReport(items: List[WorkspaceDocumentDiagnosticReport] = Nil)

  // Workspace

  object WorkspaceSymbol:
    // Encoder anchor: derived once here so use sites share it instead of re-deriving.
    given encodable: WorkspaceSymbol is Json.Encodable = Json.EncodableDerivation.derived

    given decodable: WorkspaceSymbol is Json.Decodable =
      // A pure, throwing instance: the derivation runs under one local throwing tactic (a
      // local `given`, not the polymorphic `strategies.throwUnsafely`, whose per-summon mint
      // inside the derivation's field thunks cannot flow into their capture roots), and a
      // decode failure surfaces as a `Json.Error` handled at the transport. Sealed pure so the
      // instance can live in this object: a tracked field would make the object a capability.
      given tactic: Tactic[Json.Error] = Tactic.Throw()
      Json.DecodableDerivation.derived

  case class WorkspaceSymbol
    ( name:          Text,
      kind:          SymbolKind,
      tags:          Optional[List[SymbolTag]] = Unset,
      location:      Location,
      containerName: Optional[Text]            = Unset,
      data:          Optional[Json]            = Unset )

  object FileEvent:
    // Encoder anchor: derived once here so use sites share it instead of re-deriving.
    given encodable: FileEvent is Json.Encodable = Json.EncodableDerivation.derived

    given decodable: FileEvent is Json.Decodable =
      // A pure, throwing instance: the derivation runs under one local throwing tactic (a
      // local `given`, not the polymorphic `strategies.throwUnsafely`, whose per-summon mint
      // inside the derivation's field thunks cannot flow into their capture roots), and a
      // decode failure surfaces as a `Json.Error` handled at the transport. Sealed pure so the
      // instance can live in this object: a tracked field would make the object a capability.
      given tactic: Tactic[Json.Error] = Tactic.Throw()
      Json.DecodableDerivation.derived

  case class FileEvent(uri: Text, `type`: FileChangeType)

  object WorkspaceFoldersChangeEvent:
    // Encoder anchor: derived once here so use sites share it instead of re-deriving.
    given encodable: WorkspaceFoldersChangeEvent is Json.Encodable =
      Json.EncodableDerivation.derived

    given decodable: WorkspaceFoldersChangeEvent is Json.Decodable =
      // A pure, throwing instance: the derivation runs under one local throwing tactic (a
      // local `given`, not the polymorphic `strategies.throwUnsafely`, whose per-summon mint
      // inside the derivation's field thunks cannot flow into their capture roots), and a
      // decode failure surfaces as a `Json.Error` handled at the transport. Sealed pure so the
      // instance can live in this object: a tracked field would make the object a capability.
      given tactic: Tactic[Json.Error] = Tactic.Throw()
      Json.DecodableDerivation.derived

  case class WorkspaceFoldersChangeEvent(added: List[Folder], removed: List[Folder])

  object FileCreate:
    // Encoder anchor: derived once here so use sites share it instead of re-deriving.
    given encodable: FileCreate is Json.Encodable = Json.EncodableDerivation.derived

    given decodable: FileCreate is Json.Decodable =
      // A pure, throwing instance: the derivation runs under one local throwing tactic (a
      // local `given`, not the polymorphic `strategies.throwUnsafely`, whose per-summon mint
      // inside the derivation's field thunks cannot flow into their capture roots), and a
      // decode failure surfaces as a `Json.Error` handled at the transport. Sealed pure so the
      // instance can live in this object: a tracked field would make the object a capability.
      given tactic: Tactic[Json.Error] = Tactic.Throw()
      Json.DecodableDerivation.derived

  case class FileCreate(uri: Text)

  object FileRename:
    // Encoder anchor: derived once here so use sites share it instead of re-deriving.
    given encodable: FileRename is Json.Encodable = Json.EncodableDerivation.derived

    given decodable: FileRename is Json.Decodable =
      // A pure, throwing instance: the derivation runs under one local throwing tactic (a
      // local `given`, not the polymorphic `strategies.throwUnsafely`, whose per-summon mint
      // inside the derivation's field thunks cannot flow into their capture roots), and a
      // decode failure surfaces as a `Json.Error` handled at the transport. Sealed pure so the
      // instance can live in this object: a tracked field would make the object a capability.
      given tactic: Tactic[Json.Error] = Tactic.Throw()
      Json.DecodableDerivation.derived

  case class FileRename(oldUri: Text, newUri: Text)

  object FileDelete:
    // Encoder anchor: derived once here so use sites share it instead of re-deriving.
    given encodable: FileDelete is Json.Encodable = Json.EncodableDerivation.derived

    given decodable: FileDelete is Json.Decodable =
      // A pure, throwing instance: the derivation runs under one local throwing tactic (a
      // local `given`, not the polymorphic `strategies.throwUnsafely`, whose per-summon mint
      // inside the derivation's field thunks cannot flow into their capture roots), and a
      // decode failure surfaces as a `Json.Error` handled at the transport. Sealed pure so the
      // instance can live in this object: a tracked field would make the object a capability.
      given tactic: Tactic[Json.Error] = Tactic.Throw()
      Json.DecodableDerivation.derived

  case class FileDelete(uri: Text)

  // Diagnostics and window messages

  object Diagnostic:
    // Encoder anchor: derived once here so use sites share it instead of re-deriving.
    given encodable: Diagnostic is Json.Encodable = Json.EncodableDerivation.derived

    given decodable: Diagnostic is Json.Decodable =
      // A pure, throwing instance: the derivation runs under one local throwing tactic (a
      // local `given`, not the polymorphic `strategies.throwUnsafely`, whose per-summon mint
      // inside the derivation's field thunks cannot flow into their capture roots), and a
      // decode failure surfaces as a `Json.Error` handled at the transport. Sealed pure so the
      // instance can live in this object: a tracked field would make the object a capability.
      given tactic: Tactic[Json.Error] = Tactic.Throw()
      Json.DecodableDerivation.derived

  case class Diagnostic
    ( range:    Range,
      severity: Optional[DiagnosticSeverity] = Unset,
      code:     Optional[Text]               = Unset,
      source:   Optional[Text]               = Unset,
      message:  Text,
      relatedInformation: Optional[List[DiagnosticRelatedInformation]] = Unset,
      tags:               Optional[List[DiagnosticTag]]                = Unset,
      codeDescription:    Optional[CodeDescription]                    = Unset,
      data:               Optional[Json]                               = Unset )

  // Another place a diagnostic concerns, with what is to be said of it there.
  case class DiagnosticRelatedInformation(location: Location, message: Text)

  // Where a diagnostic's code is explained: the address of a rule's page.
  case class CodeDescription(href: Text)

  object DiagnosticTag:
    given encodable: DiagnosticTag is Json.Encodable =
      Json.Encodable({ () => Morphology.Whole }): value => (value.ordinal + 1).in[Json]

    // Captures the caller's tactic, which a malformed wire integer raises through.
    given decodable: (tactic: Tactic[Json.Error])
    =>  ( (DiagnosticTag is Json.Decodable)^{tactic} ) =

      Json.Decodable(Morphology.Whole): json => DiagnosticTag.fromOrdinal(json.as[Int] - 1)

  // How an editor is to render the code a diagnostic covers: faded, for what is unused, or
  // struck through, for what is deprecated.
  enum DiagnosticTag derives Discernible:
    case Unnecessary, Deprecated


  case class MessageActionItem(title: Text)

  // Integer-valued enumerations. The Language Server Protocol numbers these on the wire, so the
  // codecs map to integers rather than to strings (cf. the string-valued enums in synesthesia's
  // MCP module). Most are numbered from 1, so the ordinal is offset by one; `TextDocumentSyncKind`
  // is numbered from 0, so its ordinal is used directly.

  object DiagnosticSeverity:
    given encodable: DiagnosticSeverity is Json.Encodable =
      Json.Encodable({ () => Morphology.Whole }): severity => (severity.ordinal + 1).in[Json]

    // Captures the caller's tactic, which a malformed wire integer raises through.
    given decodable: (tactic: Tactic[Json.Error])
    =>  ( (DiagnosticSeverity is Json.Decodable)^{tactic} ) =

      Json.Decodable(Morphology.Whole): json => DiagnosticSeverity.fromOrdinal(json.as[Int] - 1)

  enum DiagnosticSeverity derives Discernible:
    case Error, Warning, Information, Hint

  object MessageType:
    given encodable: MessageType is Json.Encodable =
      Json.Encodable({ () => Morphology.Whole }): level => (level.ordinal + 1).in[Json]

    // Captures the caller's tactic, which malformed input raises through.
    given decodable: (tactic: Tactic[Json.Error])
    =>  ( (MessageType is Json.Decodable)^{tactic} ) =

      Json.Decodable(Morphology.Whole): json => MessageType.fromOrdinal(json.as[Int] - 1)

  enum MessageType:
    case Error, Warning, Info, Log

  object TextDocumentSyncKind:
    given encodable: TextDocumentSyncKind is Json.Encodable =
      Json.Encodable{ () => Morphology.Whole }(_.ordinal.in[Json])

    // Captures the caller's tactic, which malformed input raises through.
    given decodable: (tactic: Tactic[Json.Error])
    =>  ( (TextDocumentSyncKind is Json.Decodable)^{tactic} ) =

      Json.Decodable(Morphology.Whole): json => TextDocumentSyncKind.fromOrdinal(json.as[Int])

  enum TextDocumentSyncKind derives Discernible:
    case None, Full, Incremental

  object CompletionItemKind:
    given encodable: CompletionItemKind is Json.Encodable =
      Json.Encodable({ () => Morphology.Whole }): kind => (kind.ordinal + 1).in[Json]

    // Captures the caller's tactic, which malformed input raises through.
    given decodable: (tactic: Tactic[Json.Error])
    =>  ( (CompletionItemKind is Json.Decodable)^{tactic} ) =

      Json.Decodable(Morphology.Whole): json => CompletionItemKind.fromOrdinal(json.as[Int] - 1)

  enum CompletionItemKind:
    case Text, Method, Function, Constructor, Field, Variable, Class, Interface, Module, Property,
      Unit, Value, Enum, Keyword, Snippet, Color, File, Reference, Folder, EnumMember, Constant,
      Struct, Event, Operator, TypeParameter

  object SymbolKind:
    given encodable: SymbolKind is Json.Encodable =
      Json.Encodable({ () => Morphology.Whole }): kind => (kind.ordinal + 1).in[Json]

    // Captures the caller's tactic, which malformed input raises through.
    given decodable: (tactic: Tactic[Json.Error])
    =>  ( (SymbolKind is Json.Decodable)^{tactic} ) =

      Json.Decodable(Morphology.Whole): json => SymbolKind.fromOrdinal(json.as[Int] - 1)

  enum SymbolKind:
    case File, Module, Namespace, Package, Class, Method, Property, Field, Constructor, Enum,
      Interface, Function, Variable, Constant, `String`, Number, `Boolean`, `Array`, `Object`,
      Key, `Null`, EnumMember, Struct, Event, Operator, TypeParameter

  object DocumentHighlightKind:
    given encodable: DocumentHighlightKind is Json.Encodable =
      Json.Encodable({ () => Morphology.Whole }): kind => (kind.ordinal + 1).in[Json]

    // Captures the caller's tactic, which malformed input raises through.
    given decodable: (tactic: Tactic[Json.Error])
    =>  ( (DocumentHighlightKind is Json.Decodable)^{tactic} ) =

      Json.Decodable(Morphology.Whole): json => DocumentHighlightKind.fromOrdinal(json.as[Int] - 1)

  enum DocumentHighlightKind derives Discernible:
    case Text, Read, Write

  object TextDocumentSaveReason:
    given encodable: TextDocumentSaveReason is Json.Encodable =
      Json.Encodable({ () => Morphology.Whole }): reason => (reason.ordinal + 1).in[Json]

    // Captures the caller's tactic, which malformed input raises through.
    given decodable: (tactic: Tactic[Json.Error])
    =>  ( (TextDocumentSaveReason is Json.Decodable)^{tactic} ) =

      Json.Decodable(Morphology.Whole): json => TextDocumentSaveReason.fromOrdinal(json.as[Int] - 1)

  enum TextDocumentSaveReason:
    case Manual, AfterDelay, FocusOut

  object SymbolTag:
    given encodable: SymbolTag is Json.Encodable =
      Json.Encodable({ () => Morphology.Whole }): tag => (tag.ordinal + 1).in[Json]

    // Captures the caller's tactic, which malformed input raises through.
    given decodable: (tactic: Tactic[Json.Error])
    =>  ( (SymbolTag is Json.Decodable)^{tactic} ) =

      Json.Decodable(Morphology.Whole): json => SymbolTag.fromOrdinal(json.as[Int] - 1)

  enum SymbolTag:
    case Deprecated

  object InlayHintKind:
    given encodable: InlayHintKind is Json.Encodable =
      Json.Encodable({ () => Morphology.Whole }): kind => (kind.ordinal + 1).in[Json]

    // Captures the caller's tactic, which malformed input raises through.
    given decodable: (tactic: Tactic[Json.Error])
    =>  ( (InlayHintKind is Json.Decodable)^{tactic} ) =

      Json.Decodable(Morphology.Whole): json => InlayHintKind.fromOrdinal(json.as[Int] - 1)

  enum InlayHintKind derives Discernible:
    case Type, Parameter

  object FileChangeType:
    given encodable: FileChangeType is Json.Encodable =
      Json.Encodable({ () => Morphology.Whole }): kind => (kind.ordinal + 1).in[Json]

    // Captures the caller's tactic, which malformed input raises through.
    given decodable: (tactic: Tactic[Json.Error])
    =>  ( (FileChangeType is Json.Decodable)^{tactic} ) =

      Json.Decodable(Morphology.Whole): json => FileChangeType.fromOrdinal(json.as[Int] - 1)

  enum FileChangeType:
    case Created, Changed, Deleted

  // The lines of a text: the one account of where each begins and ends, and of how a protocol
  // position and an offset into the text are each found from the other. It is what an open
  // document reads its positions by, and is public so that a text which is not an open
  // document — one as it was last saved, or as it was some versions ago — is read by the same
  // rules. Offsets are in UTF-16 code units, which is both the protocol's default position
  // encoding and the unit of `Text`'s underlying characters, so nothing is transcoded. Lines are
  // delimited by `\n`, `\r\n` or `\r`, per the protocol.
  object Lines:
    def apply(text: Text): Lines =
      // The first line starts at offset 0; each line ending is that line's end, and adds the
      // next line's start. The last line ends where the text does.
      val starts = Scroll[Int]()
      val ends = Scroll[Int]()
      starts.append(0)
      val string: String = text.s
      var next: Int = 0

      while next < string.length do
        val char = string.charAt(next)

        if char == '\n' then
          ends.append(next)
          starts.append(next + 1)
        else if char == '\r' then
          ends.append(next)
          if next + 1 < string.length && string.charAt(next + 1) == '\n' then next += 1
          starts.append(next + 1)

        next += 1

      ends.append(string.length)
      new Lines(text, starts.freeze, ends.freeze)

  final class Lines private (val text: Text, starts: Array[Int]^{}, ends: Array[Int]^{}):
    def count: Int = starts.length

    // The offset of a protocol position, clamped (as the protocol requires) to the text: a
    // line beyond the end resolves to the end of the text, and a character beyond the end of
    // its line resolves to the end of that line, which is before its terminator and not after
    // it: an editor does send a character past a line's end, and one taken into the next line
    // would have a range which ends there remove the line break.
    def offset(position: Position): Ordinal = offset0(position).z

    // The position of an offset, which is clamped to the text. An offset within a line's
    // terminator is a character past that line's end.
    def position(offset: Ordinal): Position = position0(offset.n0)

    // The content of a line, without its terminator.
    def line(number: Int): Optional[Text] =
      if number < 0 || number >= starts.length then Unset else
        // The index is below `starts.length`, by the test before it; there is one end for
        // each start.
        text.segment(starts.readUnchecked(number).z till ends.readUnchecked(number).z)

    // The text within a protocol range. The end is no earlier than the start.
    def apply(range: Range): Text =
      val start = offset0(range.start)
      val end = java.lang.Math.max(offset0(range.end), start)
      text.segment(start.z till end.z)

    private[exegesis] def offset0(position: Position): Int =
      if position.line < 0 then 0
      else if position.line >= starts.length then text.length
      else
        // Each index read is below `starts.length`, by the tests before it; there is one end
        // for each start.
        val start = starts.readUnchecked(position.line)
        val limit = ends.readUnchecked(position.line)

        java.lang.Math.min(start + java.lang.Math.max(position.character, 0), limit)

    private[exegesis] def position0(offset: Int): Position =
      val point = java.lang.Math.min(java.lang.Math.max(offset, 0), text.length)
      var line: Int = starts.length - 1
      // `line` falls from the last index, and never below zero.
      while line > 0 && starts.readUnchecked(line) > point do line -= 1
      Position(line, point - starts.readUnchecked(line))

  object Document:
    private[exegesis] def state(uri: Text, language: Text, version: Int, text: Text): State =
      State(uri, language, version, text)

    // The store-side record of one open document: an immutable value, which the session
    // replaces with the next one at every edit. The line index is built once, when it is first
    // asked for. All offsets are in UTF-16 code units, which is both the protocol's default
    // position encoding and the unit of `Text`'s underlying characters, so no transcoding is
    // needed.
    private[exegesis] class State
      ( val uri: Text, val language: Text, val version: Int, val text: Text ):

      // The line index is built once, when it is first asked for.
      lazy val lines: Lines = Lines(text)

      // Applies a `didChange` batch in order: a ranged event splices at UTF-16 offsets; an
      // unranged event replaces the whole text, so full-sync clients work unchanged. With the
      // state it makes, each change is given as the edit it was, in offsets of the text before
      // that change: the text a range was written against, which is gone once it is applied.
      def edit(version: Int, changes: List[TextDocumentContentChangeEvent])
      :   (State, List[Document.Edit]) =

        var state: State = this
        var edits: List[Document.Edit] = Nil

        changes.each: change =>
          change.range match
            case range: Range =>
              val string = state.text.s
              val start = state.lines.offset0(range.start)
              val end = java.lang.Math.max(state.lines.offset0(range.end), start)

              val spliced =
                (string.substring(0, start).nn + change.text.s + string.substring(end).nn).tt

              edits = Document.Edit(start.z, end.z, change.text) :: edits
              state = State(uri, language, state.version, spliced)

            case _ =>
              edits = Document.Edit(Prim, state.text.length.z, change.text) :: edits
              state = State(uri, language, state.version, change.text)

        (State(uri, language, version, state.text), edits.reverse)

    // One change to a text, as the offsets it was made at: `text` stands where the characters
    // from `start` up to, and not including, `end` were, in UTF-16 code units of the text
    // before the change.
    case class Edit(start: Ordinal, end: Ordinal, text: Text) derives Discernible

  // A live view of one open document, lent to a handler for the duration of one dispatch. The
  // handle is a capability, so it cannot leave the handler's scope; the `Text` values it returns
  // are pure snapshots, which may. Positions and offsets are in UTF-16 code units, the protocol's
  // default encoding.
  class Document private[exegesis] (state: Document.State) extends caps.ExclusiveCapability:
    def uri: Text = state.uri
    def language: Text = state.language
    def version: Int = state.version
    def text: Text = state.text
    def lineCount: Int = state.lines.count

    // The line index of the document as it is: a pure value, which may leave the handler.
    def lines: Lines = state.lines

    // The content of a line, without its terminator.
    def line(number: Int): Optional[Text] = state.lines.line(number)

    // The text within a protocol range.
    def apply(range: Range): Text = state.lines(range)

    def offset(position: Position): Ordinal = state.lines.offset(position)
    def position(offset: Ordinal): Position = state.lines.position(offset)

    // The word (a run of letters, digits and underscores) under the given position, if any.
    def word(position: Position): Optional[Text] =
      val string = state.text.s
      val point = state.lines.offset0(position)
      def wordChar(char: Char): Boolean = char.alphanumeric || char == '_'
      var start: Int = point
      while start > 0 && wordChar(string.charAt(start - 1)) do start -= 1
      var end: Int = point
      while end < string.length && wordChar(string.charAt(end)) do end += 1
      if start == end then Unset else string.substring(start, end).nn.tt

    def fullRange: Range = Range(Position(0, 0), state.lines.position0(state.text.length))

  // The workspace facade lent to every handler: read access to the open-document store and to
  // the details the client reported at initialization, plus the client handle for sending
  // notifications. Lookups return pure snapshots, which may outlive the handler; the handle
  // itself may not.
  class Workspace private[exegesis] (session: LspSession^) extends caps.ExclusiveCapability:
    def documents: List[Text] = session.uris
    def document(uri: Text): Optional[TextDocumentItem] = session.snapshot(uri)
    def processId: Optional[Int] = session.initiation().processId
    def clientInfo: Optional[ClientInfo] = session.initiation().clientInfo
    def root: Optional[Text] = session.initiation().rootUri
    def folders: List[Folder] = session.initiation().folders
    def clientCapabilities: Json = session.initiation().capabilities

    // What the client said it can do, read by the protocol's names for it.
    def capabilities: ClientCapabilities = ClientCapabilities(session.initiation().capabilities)

    // The request this handler serves, if it serves one on a task of its own: found once, when
    // the handle is made, on the thread which serves it.
    private val request: Optional[LspSession.Request] = session.current

    // Whether the client has cancelled the request this handler serves. It has then been
    // answered `RequestCancelled`, and what the handler returns is not sent, so a handler
    // which finds it cancelled may return whatever is cheapest.
    def cancelled: Boolean = request.lay(false)(_.cancelled)

    // Has the action run when the request is cancelled, or now if it has been already: the
    // place to tell whatever the handler waits on to stop. It runs on the thread which reads
    // the client, after the handler may have returned, so it holds no capability: it offers
    // to a promise, or sets a flag, which whatever the handler waits on is watching.
    def onCancel(action: () -> Unit): Unit = request.let(_.abandon(action))

    // The tokens the client sent with the request, on which it will take progress and partial
    // results; `Unset` if it sent none.
    def workDoneToken: Optional[Json] = request.let(_.workDoneToken)
    def partialResultToken: Optional[Json] = request.let(_.partialResultToken)

    // Reports the progress of the request on its token, and says whether there was one to
    // report it on.
    def progress(value: WorkDoneProgress): Boolean =
      workDoneToken.lay(false): token =>
        session.client0.progress(token, value.in[Json])
        true

    // Sends part of the request's result on its token, and says whether there was one. What
    // is sent this way is not sent again in the result: a handler which has sent it all
    // returns an empty one.
    def partial[result: Encodable in Json](result: result): Boolean =
      partialResultToken.lay(false): token =>
        session.client0.progress(token, result.in[Json])
        true
    def trace: Optional[Text] = session.trace0()
    def client: Lsp.Client^{this} = session.client0

  // Handler context shapes. A document-scoped (`Focused`) handler is lent the current document,
  // the workspace and an error emitter; a workspace-scoped (`Ambient`) handler gets no single
  // subject document. Request payloads are tagged context parameters (`aka`), read in handler
  // bodies through the accessors below. Each shape is a single context-parameter clause: results
  // are pure, so nothing lent to a handler can leave it — by return value, closure or task.
  type Focused[result] =
    (document: Document^, workspace: Workspace^, emit: Emit[Lsp.Error]^) ?=> result

  type Focused1[payload, result] =
    (payload: payload, document: Document^, workspace: Workspace^, emit: Emit[Lsp.Error]^)
    ?=> result

  type Focused2[payload1, payload2, result] =
    ( payload1:  payload1,
      payload2:  payload2,
      document:  Document^,
      workspace: Workspace^,
      emit:      Emit[Lsp.Error]^ )
    ?=> result

  type Focused3[payload1, payload2, payload3, result] =
    ( payload1:  payload1,
      payload2:  payload2,
      payload3:  payload3,
      document:  Document^,
      workspace: Workspace^,
      emit:      Emit[Lsp.Error]^ )
    ?=> result

  type Ambient[result] = (workspace: Workspace^, emit: Emit[Lsp.Error]^) ?=> result

  type Ambient1[payload, result] =
    (payload: payload, workspace: Workspace^, emit: Emit[Lsp.Error]^) ?=> result

  type Negotiator = (ClientCapabilities, ServerCapabilities) => ServerCapabilities

  type Ambient2[payload1, payload2, result] =
    ( payload1:  payload1,
      payload2:  payload2,
      workspace: Workspace^,
      emit:      Emit[Lsp.Error]^ )
    ?=> result

  // The handler signature of each feature, named for its registration combinator.

  type ReadyHandler = Ambient[Unit]
  type TerminatingHandler = Ambient[Unit]
  type OpenedHandler = Focused[Unit]
  type ChangedHandler =
    Focused2
      [ List[TextDocumentContentChangeEvent] aka "changes",
        List[Document.Edit] aka "edits",
        Unit ]

  type SavedHandler = Focused1[Optional[Text] aka "savedText", Unit]
  type ClosedHandler = Focused[Unit]
  type SavingHandler = Focused1[TextDocumentSaveReason aka "reason", Unit]
  type SavingEditsHandler = Focused1[TextDocumentSaveReason aka "reason", List[TextEdit]]
  type HoverHandler = Focused1[Position aka "position", Optional[Hover]]

  type CompleteHandler =
    Focused2[Position aka "position", Optional[CompletionContext] aka "context", CompletionList]

  type DefinitionHandler = Focused1[Position aka "position", List[Target]]

  type ReferencesHandler =
    Focused2[Position aka "position", Boolean aka "includeDeclaration", List[Location]]

  type DocumentSymbolsHandler = Focused[List[DocumentSymbol]]
  type FormatHandler = Focused1[FormattingOptions aka "options", List[TextEdit]]
  type RenameHandler = Focused2[Position aka "position", Text aka "newName", WorkspaceEdit]

  type CodeActionsHandler =
    Focused2[Range aka "range", CodeActionContext aka "context", List[CodeAction]]

  type SignatureHelpHandler = Focused1[Position aka "position", Optional[SignatureHelp]]
  type DeclarationHandler = Focused1[Position aka "position", List[Target]]
  type TypeDefinitionHandler = Focused1[Position aka "position", List[Target]]
  type ImplementationHandler = Focused1[Position aka "position", List[Target]]
  type DocumentHighlightsHandler = Focused1[Position aka "position", List[DocumentHighlight]]
  type FoldingRangesHandler = Focused[List[FoldingRange]]
  type SelectionRangesHandler = Focused1[List[Position] aka "positions", List[SelectionRange]]
  type DocumentLinksHandler = Focused[List[DocumentLink]]
  type CodeLensesHandler = Focused[List[CodeLens]]
  type DocumentColorsHandler = Focused[List[ColorInformation]]

  type ColorPresentationsHandler =
    Focused2[Color aka "color", Range aka "range", List[ColorPresentation]]

  type FormatRangeHandler =
    Focused2[Range aka "range", FormattingOptions aka "options", List[TextEdit]]

  type FormatOnTypeHandler =
    Focused3
      [ Position aka "position",
        Text aka "character",
        FormattingOptions aka "options",
        List[TextEdit] ]

  type PrepareRenameHandler = Focused1[Position aka "position", Optional[Range]]
  type CallHierarchyHandler = Focused1[Position aka "position", List[CallHierarchyItem]]

  type IncomingCallsHandler =
    Ambient1[CallHierarchyItem aka "item", List[CallHierarchyIncomingCall]]

  type OutgoingCallsHandler =
    Ambient1[CallHierarchyItem aka "item", List[CallHierarchyOutgoingCall]]

  type TypeHierarchyHandler = Focused1[Position aka "position", List[TypeHierarchyItem]]
  type SupertypesHandler = Ambient1[TypeHierarchyItem aka "item", List[TypeHierarchyItem]]
  type SubtypesHandler = Ambient1[TypeHierarchyItem aka "item", List[TypeHierarchyItem]]
  type SemanticTokensHandler = Focused[SemanticTokens]
  type SemanticTokensDeltaHandler = Focused1[Text aka "previousResultId", SemanticTokensDelta]
  type SemanticTokensRangeHandler = Focused1[Range aka "range", SemanticTokens]
  type InlayHintsHandler = Focused1[Range aka "range", List[InlayHint]]

  type InlineValuesHandler =
    Focused2[Range aka "range", InlineValueContext aka "context", List[InlineValue]]

  type LinkedEditingRangeHandler = Focused1[Position aka "position", Optional[LinkedEditingRanges]]
  type MonikersHandler = Focused1[Position aka "position", List[Moniker]]

  type DiagnosticsHandler =
    Focused2
      [ Optional[Text] aka "identifier",
        Optional[Text] aka "previousResultId",
        DocumentDiagnosticReport ]

  type WorkspaceDiagnosticsHandler =
    Ambient2
      [ Optional[Text] aka "identifier",
        List[PreviousResultId] aka "previousResultIds",
        WorkspaceDiagnosticReport ]

  type WorkspaceSymbolsHandler = Ambient1[Text aka "query", List[WorkspaceSymbol]]
  type CommandHandler = Ambient1[Optional[List[Json]] aka "arguments", Optional[Json]]
  type ConfigurationHandler = Ambient1[Json aka "settings", Unit]
  type WatchedFilesHandler = Ambient1[List[FileEvent] aka "changes", Unit]
  type FoldersChangedHandler = Ambient1[WorkspaceFoldersChangeEvent aka "event", Unit]
  type CreatingFilesHandler = Ambient1[List[FileCreate] aka "files", Optional[WorkspaceEdit]]
  type CreatedFilesHandler = Ambient1[List[FileCreate] aka "files", Unit]
  type RenamingFilesHandler = Ambient1[List[FileRename] aka "files", Optional[WorkspaceEdit]]
  type RenamedFilesHandler = Ambient1[List[FileRename] aka "files", Unit]
  type DeletingFilesHandler = Ambient1[List[FileDelete] aka "files", Optional[WorkspaceEdit]]
  type DeletedFilesHandler = Ambient1[List[FileDelete] aka "files", Unit]
  type ResolveHandler[item] = Ambient1[item aka "item", item]

  // Contextual accessors for the handles lent to a handler.

  transparent inline def document(using document: Document^): document.type = document
  transparent inline def workspace(using workspace: Workspace^): workspace.type = workspace
  inline def client(using workspace: Workspace^): Lsp.Client^{workspace} = workspace.client

  // Contextual accessors for tagged request payloads.

  inline def position(using position: Position aka "position"): Position = position()
  inline def range(using range: Range aka "range"): Range = range()

  inline def options(using options: FormattingOptions aka "options"): FormattingOptions =
    options()

  inline def newName(using newName: Text aka "newName"): Text = newName()
  inline def character(using character: Text aka "character"): Text = character()

  inline def savedText(using savedText: Optional[Text] aka "savedText"): Optional[Text] =
    savedText()

  inline def reason(using reason: TextDocumentSaveReason aka "reason"): TextDocumentSaveReason =
    reason()

  inline def color(using color: Color aka "color"): Color = color()

  inline def positions(using positions: List[Position] aka "positions"): List[Position] =
    positions()

  inline def previousResultId(using previousResultId: Text aka "previousResultId"): Text =
    previousResultId()

  inline def identifier(using identifier: Optional[Text] aka "identifier"): Optional[Text] =
    identifier()

  inline def query(using query: Text aka "query"): Text = query()

  inline def arguments(using arguments: Optional[List[Json]] aka "arguments")
  :   Optional[List[Json]] =

    arguments()

  inline def settings(using settings: Json aka "settings"): Json = settings()

  inline def event(using event: WorkspaceFoldersChangeEvent aka "event")
  :   WorkspaceFoldersChangeEvent =

    event()

  inline def includeDeclaration(using includeDeclaration: Boolean aka "includeDeclaration")
  :   Boolean =

    includeDeclaration()

  inline def item[item](using item: item aka "item"): item = item()
  inline def context[context](using context: context aka "context"): context = context()
  inline def changes[changes](using changes: changes aka "changes"): changes = changes()
  inline def edits[edits](using edits: edits aka "edits"): edits = edits()

  inline def previousResultIds
    ( using previousResultIds: List[PreviousResultId] aka "previousResultIds" )
  :   List[PreviousResultId] =

    previousResultIds()
  inline def files[files](using files: files aka "files"): files = files()

  // Registration combinators, callable only where a registry is in scope: within the block given
  // to `listen`, or a helper method that takes `(using Lsp.Registry^)`. Each records its handler
  // in the registry, from which the server's capabilities are derived; options a capability needs
  // beyond mere presence (trigger characters, legends, diagnostic options) are parameters of the
  // registration, never guessed. Not inline: a method boundary elaborates the handler's
  // context-function type once, at the definition, whereas an inline combinator re-types it per
  // expansion — and on the 3.10 stream a second expansion in the same unit re-uses the root
  // capabilities memoized by the first, failing the root-visibility check (#1829, the upstream
  // #26547 family). The registry capability flows through the method boundary unharmed, and the
  // handles lent to a handler remain confined either way (see `exegesis.CaptureTests`).

  def ready(handler: ReadyHandler)(using registry: Lsp.Registry^): Unit =
    registry.ready0 = Lsp.Registry.Slot[ReadyHandler](handler)

  def terminating(handler: TerminatingHandler)(using registry: Lsp.Registry^): Unit =
    registry.terminating0 = Lsp.Registry.Slot[TerminatingHandler](handler)

  def opened(handler: OpenedHandler)(using registry: Lsp.Registry^): Unit =
    registry.opened0 = Lsp.Registry.Slot[OpenedHandler](handler)

  def changed(handler: ChangedHandler)(using registry: Lsp.Registry^): Unit =
    registry.changed0 = Lsp.Registry.Slot[ChangedHandler](handler)

  def saved(handler: SavedHandler)(using registry: Lsp.Registry^): Unit =
    registry.saved0 = Lsp.Registry.Slot[SavedHandler](handler)

  def closed(handler: ClosedHandler)(using registry: Lsp.Registry^): Unit =
    registry.closed0 = Lsp.Registry.Slot[ClosedHandler](handler)

  def saving(handler: SavingHandler)(using registry: Lsp.Registry^): Unit =
    registry.saving0 = Lsp.Registry.Slot[SavingHandler](handler)

  def savingEdits(handler: SavingEditsHandler)(using registry: Lsp.Registry^): Unit =
    registry.savingEdits0 = Lsp.Registry.Slot[SavingEditsHandler](handler)

  def hover(handler: HoverHandler)(using registry: Lsp.Registry^): Unit =
    registry.hover0 = Lsp.Registry.Slot[HoverHandler](handler)

  def complete(triggers: Text*)(handler: CompleteHandler)(using registry: Lsp.Registry^): Unit =
    registry.complete0 = Lsp.Registry.Slot[CompleteHandler](handler)
    registry.completeTriggers0 = triggers

  def definition(handler: DefinitionHandler)(using registry: Lsp.Registry^): Unit =
    registry.definition0 = Lsp.Registry.Slot[DefinitionHandler](handler)

  def references(handler: ReferencesHandler)(using registry: Lsp.Registry^): Unit =
    registry.references0 = Lsp.Registry.Slot[ReferencesHandler](handler)

  def documentSymbols(handler: DocumentSymbolsHandler)(using registry: Lsp.Registry^): Unit =
    registry.documentSymbols0 = Lsp.Registry.Slot[DocumentSymbolsHandler](handler)

  def format(handler: FormatHandler)(using registry: Lsp.Registry^): Unit =
    registry.format0 = Lsp.Registry.Slot[FormatHandler](handler)

  def rename(handler: RenameHandler)(using registry: Lsp.Registry^): Unit =
    registry.rename0 = Lsp.Registry.Slot[RenameHandler](handler)

  def codeActions(handler: CodeActionsHandler)(using registry: Lsp.Registry^): Unit =
    registry.codeActions0 = Lsp.Registry.Slot[CodeActionsHandler](handler)

  def signatureHelp(triggers: Text*)(handler: SignatureHelpHandler)
    ( using registry: Lsp.Registry^ )
  :   Unit =

    registry.signatureHelp0 = Lsp.Registry.Slot[SignatureHelpHandler](handler)
    registry.signatureHelpTriggers0 = triggers

  def declaration(handler: DeclarationHandler)(using registry: Lsp.Registry^): Unit =
    registry.declaration0 = Lsp.Registry.Slot[DeclarationHandler](handler)

  def typeDefinition(handler: TypeDefinitionHandler)(using registry: Lsp.Registry^): Unit =
    registry.typeDefinition0 = Lsp.Registry.Slot[TypeDefinitionHandler](handler)

  def implementation(handler: ImplementationHandler)(using registry: Lsp.Registry^): Unit =
    registry.implementation0 = Lsp.Registry.Slot[ImplementationHandler](handler)

  def documentHighlights(handler: DocumentHighlightsHandler)(using registry: Lsp.Registry^): Unit =
    registry.documentHighlights0 = Lsp.Registry.Slot[DocumentHighlightsHandler](handler)

  def foldingRanges(handler: FoldingRangesHandler)(using registry: Lsp.Registry^): Unit =
    registry.foldingRanges0 = Lsp.Registry.Slot[FoldingRangesHandler](handler)

  def selectionRanges(handler: SelectionRangesHandler)(using registry: Lsp.Registry^): Unit =
    registry.selectionRanges0 = Lsp.Registry.Slot[SelectionRangesHandler](handler)

  def documentLinks(handler: DocumentLinksHandler)(using registry: Lsp.Registry^): Unit =
    registry.documentLinks0 = Lsp.Registry.Slot[DocumentLinksHandler](handler)

  def codeLenses(handler: CodeLensesHandler)(using registry: Lsp.Registry^): Unit =
    registry.codeLenses0 = Lsp.Registry.Slot[CodeLensesHandler](handler)

  def documentColors(handler: DocumentColorsHandler)(using registry: Lsp.Registry^): Unit =
    registry.documentColors0 = Lsp.Registry.Slot[DocumentColorsHandler](handler)

  def colorPresentations(handler: ColorPresentationsHandler)(using registry: Lsp.Registry^): Unit =
    registry.colorPresentations0 = Lsp.Registry.Slot[ColorPresentationsHandler](handler)

  def formatRange(handler: FormatRangeHandler)(using registry: Lsp.Registry^): Unit =
    registry.formatRange0 = Lsp.Registry.Slot[FormatRangeHandler](handler)

  def formatOnType(first: Text, more: Text*)(handler: FormatOnTypeHandler)
    ( using registry: Lsp.Registry^ )
  :   Unit =

    registry.formatOnType0 = Lsp.Registry.Slot[FormatOnTypeHandler](handler)
    registry.formatOnTypeFirst0 = first
    registry.formatOnTypeMore0 = more

  def prepareRename(handler: PrepareRenameHandler)(using registry: Lsp.Registry^): Unit =
    registry.prepareRename0 = Lsp.Registry.Slot[PrepareRenameHandler](handler)

  // The three call-hierarchy handlers are registered together, so the capability is atomic.
  def callHierarchy(prepare: CallHierarchyHandler)
    ( incoming: IncomingCallsHandler, outgoing: OutgoingCallsHandler )
    ( using registry: Lsp.Registry^ )
  :   Unit =

    registry.prepareCallHierarchy0 = Lsp.Registry.Slot[CallHierarchyHandler](prepare)
    registry.incomingCalls0 = Lsp.Registry.Slot[IncomingCallsHandler](incoming)
    registry.outgoingCalls0 = Lsp.Registry.Slot[OutgoingCallsHandler](outgoing)

  def typeHierarchy(prepare: TypeHierarchyHandler)
    ( supertypes: SupertypesHandler, subtypes: SubtypesHandler )
    ( using registry: Lsp.Registry^ )
  :   Unit =

    registry.prepareTypeHierarchy0 = Lsp.Registry.Slot[TypeHierarchyHandler](prepare)
    registry.supertypes0 = Lsp.Registry.Slot[SupertypesHandler](supertypes)
    registry.subtypes0 = Lsp.Registry.Slot[SubtypesHandler](subtypes)

  def semanticTokens(legend: SemanticTokensLegend)
    ( handler: SemanticTokensHandler )
    ( using registry: Lsp.Registry^ )
  :   Unit =

    registry.semanticTokens0 = Lsp.Registry.Slot[SemanticTokensHandler](handler)
    registry.semanticTokensLegend0 = legend

  def semanticTokensDelta(handler: SemanticTokensDeltaHandler)
    ( using registry: Lsp.Registry^ )
  :   Unit =

    registry.semanticTokensDelta0 = Lsp.Registry.Slot[SemanticTokensDeltaHandler](handler)

  def semanticTokensRange(handler: SemanticTokensRangeHandler)
    ( using registry: Lsp.Registry^ )
  :   Unit =

    registry.semanticTokensRange0 = Lsp.Registry.Slot[SemanticTokensRangeHandler](handler)

  def inlayHints(handler: InlayHintsHandler)(using registry: Lsp.Registry^): Unit =
    registry.inlayHints0 = Lsp.Registry.Slot[InlayHintsHandler](handler)

  def inlineValues(handler: InlineValuesHandler)(using registry: Lsp.Registry^): Unit =
    registry.inlineValues0 = Lsp.Registry.Slot[InlineValuesHandler](handler)

  def linkedEditingRange(handler: LinkedEditingRangeHandler)(using registry: Lsp.Registry^): Unit =
    registry.linkedEditingRange0 = Lsp.Registry.Slot[LinkedEditingRangeHandler](handler)

  def monikers(handler: MonikersHandler)(using registry: Lsp.Registry^): Unit =
    registry.monikers0 = Lsp.Registry.Slot[MonikersHandler](handler)

  def diagnostics(options: DiagnosticOptions)(handler: DiagnosticsHandler)
    ( using registry: Lsp.Registry^ )
  :   Unit =

    registry.diagnostics0 = Lsp.Registry.Slot[DiagnosticsHandler](handler)
    registry.diagnosticOptions0 = options

  // The diagnostics of the whole workspace, which a client pulls where `diagnostics` answers
  // for one document. Registering it is what advertises `workspaceDiagnostics`, whether or not
  // `diagnostics` is registered too.
  def workspaceDiagnostics(handler: WorkspaceDiagnosticsHandler)(using registry: Lsp.Registry^)
  :   Unit =

    registry.workspaceDiagnostics0 = Lsp.Registry.Slot[WorkspaceDiagnosticsHandler](handler)

  def workspaceSymbols(handler: WorkspaceSymbolsHandler)(using registry: Lsp.Registry^): Unit =
    registry.workspaceSymbols0 = Lsp.Registry.Slot[WorkspaceSymbolsHandler](handler)

  // Each command is registered under its own name; `workspace/executeCommand` requests are
  // multiplexed across them, and an unregistered command yields an `InvalidParams` error
  // response.
  def command(name: Text)(handler: CommandHandler)(using registry: Lsp.Registry^): Unit =
    registry.commands0 =
      (name, Lsp.Registry.Slot[CommandHandler](handler): AnyRef) :: registry.commands0

    registry.commandNames0 = name :: registry.commandNames0

  def configuration(handler: ConfigurationHandler)(using registry: Lsp.Registry^): Unit =
    registry.configuration0 = Lsp.Registry.Slot[ConfigurationHandler](handler)

  def watchedFiles(handler: WatchedFilesHandler)(using registry: Lsp.Registry^): Unit =
    registry.watchedFiles0 = Lsp.Registry.Slot[WatchedFilesHandler](handler)

  def foldersChanged(handler: FoldersChangedHandler)(using registry: Lsp.Registry^): Unit =
    registry.foldersChanged0 = Lsp.Registry.Slot[FoldersChangedHandler](handler)

  def creatingFiles(handler: CreatingFilesHandler)(using registry: Lsp.Registry^): Unit =
    registry.creatingFiles0 = Lsp.Registry.Slot[CreatingFilesHandler](handler)

  def createdFiles(handler: CreatedFilesHandler)(using registry: Lsp.Registry^): Unit =
    registry.createdFiles0 = Lsp.Registry.Slot[CreatedFilesHandler](handler)

  def renamingFiles(handler: RenamingFilesHandler)(using registry: Lsp.Registry^): Unit =
    registry.renamingFiles0 = Lsp.Registry.Slot[RenamingFilesHandler](handler)

  def renamedFiles(handler: RenamedFilesHandler)(using registry: Lsp.Registry^): Unit =
    registry.renamedFiles0 = Lsp.Registry.Slot[RenamedFilesHandler](handler)

  def deletingFiles(handler: DeletingFilesHandler)(using registry: Lsp.Registry^): Unit =
    registry.deletingFiles0 = Lsp.Registry.Slot[DeletingFilesHandler](handler)

  def deletedFiles(handler: DeletedFilesHandler)(using registry: Lsp.Registry^): Unit =
    registry.deletedFiles0 = Lsp.Registry.Slot[DeletedFilesHandler](handler)

  def resolveCompletion(handler: ResolveHandler[CompletionItem])
    ( using registry: Lsp.Registry^ )
  :   Unit =

    registry.resolveCompletion0 = Lsp.Registry.Slot[ResolveHandler[CompletionItem]](handler)

  def resolveCodeAction(handler: ResolveHandler[CodeAction])(using registry: Lsp.Registry^): Unit =
    registry.resolveCodeAction0 = Lsp.Registry.Slot[ResolveHandler[CodeAction]](handler)

  def resolveCodeLens(handler: ResolveHandler[CodeLens])(using registry: Lsp.Registry^): Unit =
    registry.resolveCodeLens0 = Lsp.Registry.Slot[ResolveHandler[CodeLens]](handler)

  def resolveDocumentLink(handler: ResolveHandler[DocumentLink])
    ( using registry: Lsp.Registry^ )
  :   Unit =

    registry.resolveDocumentLink0 = Lsp.Registry.Slot[ResolveHandler[DocumentLink]](handler)

  def resolveInlayHint(handler: ResolveHandler[InlayHint])(using registry: Lsp.Registry^): Unit =
    registry.resolveInlayHint0 = Lsp.Registry.Slot[ResolveHandler[InlayHint]](handler)

  def resolveWorkspaceSymbol(handler: ResolveHandler[WorkspaceSymbol])
    ( using registry: Lsp.Registry^ )
  :   Unit =

    registry.resolveWorkspaceSymbol0 = Lsp.Registry.Slot[ResolveHandler[WorkspaceSymbol]](handler)

  // An escape hatch: adjusts the derived capabilities, applied last, at initialization. The
  // adjuster is pure, like a handler's result: it computes new capabilities from old and may
  // retain nothing.
  def capabilities(adjust: ServerCapabilities -> ServerCapabilities)
    ( using registry: Lsp.Registry^ )
  :   Unit =

    registry.adjust0 = adjust

  // Decides the capabilities when `initialize` arrives, which is the first time a server knows
  // what its client can do, and may be the first time it knows what it can do itself: one
  // which answers from other processes can say only then which of them are running. The
  // adjuster is given what the client sent and the capabilities derived from the
  // registrations (after `capabilities`' adjuster, if there is one), and what it returns is
  // what the server advertises. It may read whatever is in its scope.
  def negotiate(adjust: Negotiator)(using registry: Lsp.Registry^): Unit =
    registry.negotiate0 = Lsp.Registry.Slot[Negotiator](adjust)

  // The JSON-RPC dispatcher for an arbitrary implementation of the `Lsp` trait: the low-level
  // escape hatch, and the routing used by `listen`.
  def dispatcher(server: Lsp): Json => Optional[Json] = Lsp.Dispatch(server)

  // A request made of the peer, whose refusal is raised as an `Lsp.Error`: a fault it reports
  // as an error response arrives as a `JsonRpc.Error` carrying the wire code, which is exactly
  // the vocabulary of `Lsp.Error.Reason`; a code outside the standard set is reported as
  // `Internal`, with the peer's own message as the detail.
  private[exegesis] def asked[result](block: => result)(using Tactic[Lsp.Error]): result =
    try block catch case error: JsonRpc.Error =>
      abort:
        Lsp.Error
          ( error.code.let(Lsp.Error.reason(_)).or(Lsp.Error.Reason.Internal), error.detail )

  // The method a message names, or `Unset` if it names none — which marks it a response.
  private[exegesis] def method(json: Json): Optional[Text] = envelope(json).method

  // The id a message correlates on, for a message of any kind. `JsonRpc.Request` and
  // `JsonRpc.Response` each demand a member — `method`, `result` — that the other kind lacks, and
  // an error response has neither, so neither can read the id of an arbitrary message.
  private[exegesis] def identifier(json: Json): Optional[Json] = envelope(json).id

  private[exegesis] def envelope(json: Json): Envelope = safely(json.as[Envelope]).or(Envelope())

  // The `params` of a message, or the whole message if it has none.
  private[exegesis] def params(json: Json): Json =
    import dynamicAccess.dynamicJson
    try json.params catch case _: Exception => json

  // An unreadable id is simply absent.
  private[exegesis] def requestId(json: Json): Optional[Json] =
    safely(json.as[JsonRpc.Request]).let(_.id)

  // An observer of the raw traffic crossing the transport, for a server that exposes a log of the
  // messages it exchanges. Each message is reported as the text that was read from — or framed
  // onto — the wire, before parsing, so a malformed message is observed too. Both methods are
  // abstract: a concrete default would oblige every implementation to write `override`, which
  // costs more than the one-line no-op it saves.
  object Observer:
    // The default: a server that does not expose its traffic pays nothing for the hook.
    // An `Observer` is a capability class, so an instance is `^`-typed; this one captures
    // nothing, and the fresh capability it constitutes is laundered away once, so the silent
    // observer is a pure value, storable in this object and as a default argument.
    // [construction-fresh] silent observer's fresh capability laundered
    val Silent: Observer^{} = caps.unsafe.unsafeAssumePure:
      new Observer:
        def received(message: Text): Unit = ()
        def sent(message: Text): Unit = ()

    // Supplied contextually, as for `Listener.quiet`.
    given silent: (Observer^{}) = Silent

  // A shared capability: the writer task reports what it sends and the reader task what it
  // receives, so an observer is called from two tasks at once and must be safe to.
  trait Observer extends anticipation.Durable:
    def received(message: Text): Unit
    def sent(message: Text): Unit

  object Listener:
    // The default: an editor that sends but never listens. Legitimate for a one-shot query, and
    // the right default for a proxy, which relays what it receives rather than acting on it.
    object Quiet extends Listener

    // Supplied contextually, so that a listener never has to be bound to a name at the use site:
    // an instance capturing the session's monitor would hide it from everything defined after it.
    given quiet: Listener = Quiet

  // The inbound half of a client's exchange with a server: the notifications a server sends
  // unbidden, and the requests it makes of its client. Unlike `Observer`, whose two methods are
  // abstract, every method here has a no-op default — a listener implements only the handful of
  // messages it acts on, out of a surface that grows with the protocol.
  trait Listener:
    def diagnostics(uri: Text, version: Optional[Int], reports: List[Diagnostic]): Unit = ()
    def message(kind: MessageType, text: Text): Unit = ()
    def log(kind: MessageType, text: Text): Unit = ()
    def trace(text: Text): Unit = ()
    def telemetry(payload: Json): Unit = ()
    def progress(token: Json, value: Json): Unit = ()
    def cancel(id: Json): Unit = ()

    // The requests a server makes of its client which are modelled, each answered when its
    // method returns: a token made for progress, capabilities claimed and withdrawn, a refresh
    // of what the client shows (`semanticTokens`, `inlayHint`, `codeLens`, `diagnostic` or
    // `inlineValue`), an edit to apply, and settings asked for.
    def createProgress(token: Json): Unit = ()
    def register(registrations: List[Registration]): Unit = ()
    def unregister(unregistrations: List[Unregistration]): Unit = ()
    def refresh(shown: Text): Unit = ()

    def applyEdit(label: Optional[Text], edit: WorkspaceEdit): ApplyWorkspaceEditResult =
      ApplyWorkspaceEditResult(false, t"this client applies no edits")

    def configuration(items: List[ConfigurationItem]): List[Json] =
      items.map { item => Json.ast(Json.Ast(Json.JsonNull)) }

    // Any request a server makes of its client, raw: asked first, for every request, and
    // answering for those which are not modelled (`window/showMessageRequest`, and whatever
    // else a particular server asks for). `Unset` leaves a modelled request to its method
    // above, and answers any other with JSON `null`, which a server must tolerate for a
    // capability its client never claimed.
    def request(method: Text, params: Json): Optional[Json] = Unset

    // Every message the server sends, before the session routes it to the handlers above.
    // Returning `true` means the message has been dealt with and should be routed no further,
    // which is what a proxy — relaying messages rather than acting on them, responses included —
    // needs, and what the named handlers cannot express.
    def intercept(message: Json): Boolean = false

  // What a proxy does with a message it has been shown.
  enum Transit:
    // Pass it on unchanged: the default, and what happens to everything unregistered.
    case Forward

    // Pass on this message instead.
    case Rewrite(message: Json)

    // Swallow it. A request dropped on the way out is never answered, so drop notifications, or
    // answer the request here instead.
    case Drop

    // Answer the request without troubling the server, which never sees it. Ignored for a
    // message that is not a request.
    case Answer(result: Json)

  // Establishes a session with a language server: opens the channel to it, starts a writer draining
  // the connection's outgoing messages onto it and a reader routing what comes back, lends the
  // connection, and tears everything down afterwards.
  //
  // The reader is its own task, which is what lets a caller block on a response: a request awaits
  // its promise while the reader goes on reading, so several requests may be in flight at once and
  // may be answered out of order. (A server, whose handlers run on the thread reading its input,
  // cannot do the same — hence the notifications-only restriction documented on `Lsp.Client`, which
  // does not apply in this direction.)
  object Sessional:
    // A free function, not a method: the reader is supplied as a partly-applied `pump`, whose
    // closure captures the observer, and a method of the session would have that same observer in
    // its own prefix — an overlap separation checking rejects.
    // The two sides of a transport, as the exchange's tasks run them: the sink and the channel
    // are minted *inside* the writer and reader tasks, each under its task's own tactic, so a
    // truncated write or read, or a malformed frame, is that task's fault, reported to the
    // probate, and neither task retains a tactic from outside. An instance captures only what a
    // task may retain: the observer, a stream or a job.
    private[exegesis] trait Writing:
      def sink(using Tactic[Truncation.Error]): (Intake[Data] over Credit)^

    private[exegesis] trait Reading:
      def read(receive: Text => Unit)(using Tactic[Framing.Error | Truncation.Error]): Unit

    private[exegesis] def exchange[result]
      ( listener: Lsp.Listener,
        observer: Lsp.Observer,
        writing:  Writing^{caps.any.only[anticipation.Durable]},
        reading:  Reading^{caps.any.only[anticipation.Durable]} )
      ( lambda: Lsp.Connection => result )
      ( using Monitor, Probate, Diagnostics )
    :   result =

      import Json.jsonEncodableInText

      // A local of this method, lent to `lambda` and dead once `lambda` returns.
      val connection: Lsp.Connection = Lsp.Connection()
      val inbound: Lsp.Client = LspInbound(listener)

      // As in `Lsp.listen`, the dispatch closure is a local of this method and its target is
      // confined to it.
      // Pure: the dispatcher closes only over the (pure-typed) inbound client.
      val dispatch: Json ->{caps.any.only[anticipation.Durable]} Optional[Json] =
        JsonRpc.serve[Lsp.Client](inbound)

      val modelled: List[Text] = JsonRpc.methods[Lsp.Client]

      // A single writer, so writes never interleave. The observer sees the encoded body, not the
      // framing, matching `listen`.
      // The writer task owns the sink it frames messages onto.
      val writer = async[Relenting[Unit], Truncation.Error]: (_, tactic) ?=>
        val sink0 = writing.sink(using tactic)

        // The stdlib view is drained element by element, without memoizing the live chain; the
        // sink is finished when the drain ends, or when the task is cancelled.
        try
          connection.outgoing.each: json =>
            val body: Text = json.encode
            observer.sent(body)
            sink0.put(LspTransport.frame(body))
            sink0.flush()
        finally sink0.finish()

        relent()

      // The channel is read by a partly-applied `pump`, rather than by handing the stream over: the
      // stream is single-owner, so it is minted and consumed within the reader task, which also
      // keeps this thread off the channel's first refill — a blocking read that would otherwise
      // happen before the writer that unblocks it has started.
      val reader = async[Relenting[Unit], Framing.Error | Truncation.Error]: (_, tactic) ?=>
        given Tactic[Framing.Error | Truncation.Error] = tactic

        reading.read: message =>
          safely(message.as[Json]).let: json =>
            if listener.intercept(json) then Unset
            else Lsp.method(json).lay(dispatch(json)): method =>
              // A notification this client models is dispatched to the listener's handler, and
              // any other is ignored; a request is answered.
              val id: Optional[Json] = Lsp.requestId(json)

              val raw: Optional[Json] =
                id.let { _ => listener.request(method, Lsp.params(json)) }

              // A request the listener answered raw is answered so; one which is modelled
              // is answered by the listener's method for it; any other, with `null`.
              id.lay(if modelled.has(method) then dispatch(json) else Unset): id =>
                if raw.absent && modelled.has(method) then dispatch(json).let(connection.put)
                else
                  val answer = raw.or(Json.ast(Json.Ast(Unset)))
                  connection.put(JsonRpc.Response("2.0", answer, id).in[Json])

        relent()

      try lambda(connection) finally
        reader.cancel()
        writer.cancel()

  class Sessional
    ( listener: Lsp.Listener = Lsp.Listener.Quiet,
      observer: Lsp.Observer = Lsp.Observer.Silent )
    ( using Monitor, Probate, Diagnostics, WorkingDirectory, Environment, Tactic[Lsp.Error] )
  extends aperture.Sessional:
    type Self = Lsp.Server
    type Result = Lsp.Connection

    def session[result](target: Lsp.Server)(lambda: (session: Result^) ?=> result): result =
      target match
        case Lsp.Server.Streams(input, output) =>
          // The sink and the channel are minted by the exchange's writer and reader tasks, each
          // under its own tactic (see `exchange`).
          val writing = new Sessional.Writing:
            def sink(using Tactic[Truncation.Error]): (Intake[Data] over Credit)^ =
              summon[(ji.OutputStream is Sink by Data over Credit)^].intake(output)

          val reading = new Sessional.Reading:
            def read(receive: Text => Unit)(using Tactic[Framing.Error | Truncation.Error]): Unit =
              val streamable = summon[(ji.InputStream is Streamable by Data over Credit)^]
              LspTransport.pump(streamable.stream(input), observer)(receive)

          Sessional.exchange(listener, observer, writing, reading)(lambda(using _))

        case Lsp.Server.Process(command) =>
          // Launched with a silent logger — an exec log has no channel to reach, since a language
          // server owns standard output — and a failure to launch reported as `Unstarted` through
          // the session's tactic, since `Sessional#session` fixes the signature.
          import eucalyptus.logging.silentLogging

          // The job retains the tactic it was started under, so that tactic is made here, from
          // the session's: a `mitigate` block has a result of the one type, which a new job
          // cannot be.
          given Tactic[Exec.Error] = summon[Tactic[Lsp.Error]].contramap: error =>
            Lsp.Error(Lsp.Error.Reason.Unstarted, error.message.text)(using error.diagnostics)

          val job = command.fork[Exit]()

          // The child is killed rather than waited for: a server that ignores `exit`, or that never
          // receives it because the exchange ended early, would otherwise outlive the session it
          // was lent to.
          val writing = new Sessional.Writing:
            def sink(using Tactic[Truncation.Error]): (Intake[Data] over Credit)^ = job.intake

          val reading = new Sessional.Reading:
            def read(receive: Text => Unit)(using Tactic[Framing.Error | Truncation.Error]): Unit =
              LspTransport.pump(job.stdout(), observer)(receive)

          try Sessional.exchange(listener, observer, writing, reading)(lambda(using _))
          finally job.abort()

  object Server:
    // Named, not anonymous: an anonymous subclass would freshen the capability types in the
    // instance's inferred `Result` (see the note on coaxial's `Sessional` instance). A listener or
    // an observer is supplied by constructing an `Lsp.Sessional` explicitly and binding it as a
    // given; the ambient instance is the silent one.
    // The listener and the observer come from the context rather than from the target: a value
    // capturing the session's monitor may not be bound to a name at the use site, and an instance
    // summoned in passing never is.
    given sessional: (monitor:     Monitor,
                      probate:     Probate,
                      diagnostics: Diagnostics,
                      working:     WorkingDirectory,
                      environment: Environment,
                      tactic:      Tactic[Lsp.Error],
                      listener:    Lsp.Listener^,
                      observer:    Lsp.Observer^)
    =>  ( Sessional^{monitor, tactic} ) =
      // The listener and the observer are sealed into the instance: both are used only while the
      // session is open — which the lambda `session` lends to bounds — and admitting them to the
      // instance's type would put a capability in the type of anything that summons it, including
      // a static object's method.
      Sessional
        // [sealed-capture] listener and observer sealed into sessional instance
        ( caps.unsafe.unsafeAssumePure(listener), caps.unsafe.unsafeAssumePure(observer) )

    // A server launched as a subprocess: how an editor starts a language server.
    def apply(command: guillotine.Command): Server = Server.Process(command)

    // A server already running behind a pair of streams. Widened to `Server`, which is what a
    // session's typeclass instance is indexed by.
    def streams(input: ji.InputStream, output: ji.OutputStream): Server =
      Server.Streams(input, output)

  // A language server this process can speak to: the far end of the exchange `listen` serves.
  // `session` — aperture's — opens the channel to it, lends a connection for the duration of a
  // lambda, and disposes of both afterwards, so neither can outlive the server that answers them.
  //
  // A plain value, holding no capability: the channel is minted when the session opens and
  // disposed of when it ends, and a stream or an intake — single-owner, and dead once the server
  // is gone — has no business being carried in a description of where to find a server.
  enum Server:
    // Standard input and output of a subprocess carry the protocol.
    case Process(command: guillotine.Command)

    // A server already running behind a pair of byte streams: one in this process, one behind a
    // socket, or a fixture in a test. `java.io` streams rather than turbulence's, for the same
    // reason: these are inert handles, and the single-owner stream and intake are minted from
    // them per session.
    case Streams(input: ji.InputStream, output: ji.OutputStream)

  // Serves an editor over the stdio transport while forwarding everything to a language server
  // upstream, amending what the block registers on the lent proxy. The block may capture the
  // monitor, which a hook needs to await an answer of its own; see `Lsp.Proxy`.
  // The registration block runs once, synchronously, and may capture the monitor freely: a
  // monitor is a durable capability.
  def proxy(upstream: Server, observer: Optional[Observer^] = Unset)
    ( register: (proxy: Lsp.Proxy^) ?=> Unit )
    ( using Stdio^, Monitor^, Probate, WorkingDirectory, Environment, Diagnostics,
            Tactic[Lsp.Error], Tactic[Framing.Error], Tactic[Truncation.Error] )
  :   Unit =

    Lsp.Proxy.run(upstream, observer.or(Observer.Silent))(register)

  // Establishes a Language Server over the stdio transport. The block registers the server's
  // feature handlers on the lent registry; once it returns, the registry is consumed and frozen,
  // the server's capabilities are derived from what was registered, and the loop serves
  // `Content-Length`-framed JSON-RPC messages from standard input until it is exhausted. A single
  // asynchronous writer drains the outgoing channel (request responses and server-initiated
  // notifications alike) and frames each message onto standard output, so writes never
  // interleave. Everything stateful — registry, session, dispatcher — is local to this call:
  // nothing capability-carrying is ever stored in an application-lifetime object. `observer`, if
  // given, sees every message in both directions as it crosses the transport.
  // The standard streams are the process's own (pure): the writer task writes to them.
  def listen(name: Text, version: Optional[Text] = Unset, observer: Optional[Observer^] = Unset)
    ( register: (registry: Lsp.Registry^) ?=> Unit )
    ( using Stdio, Monitor, Probate, Tactic[Framing.Error], Tactic[Truncation.Error] )
  :   Unit =

    import Json.jsonEncodableInText

    val registry: Lsp.Registry^ = Lsp.Registry()
    register(using registry)

    val session: LspSession^ = LspSession(registry, name, version)

    // The session is confined by its own type, and this reference to it and the dispatch
    // closures are locals of this method, so sealing it is sound; the macro cannot take a
    // capability-typed splice, and a task which serves a request may capture only what is
    // durable. What the tasks touch of the session is made for more than one thread: the store
    // of documents, the outgoing channel, and a fault slot for each request.
    // [quote-wall] dispatch macro cannot take capability-typed splice
    val served: LspSession^{} = caps.unsafe.unsafeAssumePure(session)
    val dispatch: Lsp.Dispatch.Served = Lsp.Dispatch(served)

    // The whole service of one message: its dispatch, and the conclusion which makes a fault
    // of its handler's the response.
    def answer(json: Json): Unit =
      val response: Optional[Json] =
        try dispatch(json) catch
          case error: Json.Error =>
            JsonRpc.failure(-32602, t"Invalid params", requestId(json))

          case error: Exception =>
            JsonRpc.failure(-32603, t"Internal error", requestId(json))

      served.conclude(json, response).let(served.put)

    // The requests being served, each on a task of its own, by the text of its id: the task,
    // which is waited for when the input ends, and what the request is served with, which is
    // what a cancellation of it reaches.
    val pending: proscenium.Registry.Shared[Text, (Task[Unit], LspSession.Request)] =
      proscenium.Registry.Shared()

    // The service of a request on its task. Its answer is put unless its cancellation has
    // answered it already.
    def serve(request: LspSession.Request, json: Json): Unit =
      val response: Optional[Json] =
        try dispatch(json) catch
          case error: Json.Error =>
            JsonRpc.failure(-32602, t"Invalid params", requestId(json))

          case error: Exception =>
            JsonRpc.failure(-32603, t"Internal error", requestId(json))

      val concluded: Optional[Json] = served.conclude(json, response)
      if request.settle() then concluded.let(served.put)

    // The writer drains the channel and frames each message onto stdout. The observer sees the
    // encoded body, not the framing, so both directions read alike in a log.
    // The relay is taken off the session here, so the task captures the relay (a plain value)
    // rather than the session.
    val outgoing = session.outgoing

    val writer: Task[Unit] & Cancellable = async:
      outgoing.each: json =>
        val body: Text = json.encode
        observer.or(Observer.Silent).sent(body)
        summon[Stdio].write(LspTransport.frame(body))
        summon[Stdio].out.flush()

      relent()

    // A notification is served here, on the reader, in the order it arrived, so that a
    // document's text is always what the editor last said. A request is served on a task of
    // its own, with the document it names as it is now, and the reader reads on: a handler
    // which is slow holds nothing behind it, and its reply is written when it is ready. The
    // loop ends when the session has been told to exit, before another message is waited for.
    LspTransport.pumpWhile(summon[Stdio].in.source[Data], observer.or(Observer.Silent)):
      message =>
        safely(message.as[Json]).lay(session.put(JsonRpc.failure(-32700, t"Parse error"))):
          json =>
            if session.admit(json) then
              // A cancellation is not dispatched: it finds the request it names, if that is
              // still being served, and gives it up.
              val cancelled: Optional[Json] = session.cancellation(json)

              if cancelled.present then cancelled.let: id =>
                pending(_.at(id.encode)).let { (_, request) => session.cancel(request, id) }

              else if !session.concurrent(json) then answer(json) else
                val key: Text = identifier(json).let(_.encode).or(t"")
                val request: LspSession.Request = session.request(json)

                // The task waits to be recorded before it starts, so that it is not taken
                // from the record before it is in it.
                val recorded: Promise[Unit] = Promise()

                val task: Task[Unit] = async:
                  recorded.attend()

                  try served.within(request)(serve(request, json))
                  finally pending(_.remove(key))

                pending(_(key) = (task, request))
                recorded.offer(())

        !session.ended

    // The requests still being served are waited for, and then the channel is ended, not the
    // writer: it finishes once it has written what was already put, so a reply which was
    // queued when the input ended is not lost.
    pending(_.snapshot()).values.each { (task, _) => task.attend() }
    session.stop()
    writer.attend()

  // LspClient → Lsp.Client
  // The methods a Language Server may call back on its client. As with synesthesia's `Mcp.Client`,
  // these are the server-to-client half of the protocol; the implementation is generated by the
  // `JsonRpc` `client` macro. A request waits for the client's answer, which the thread that
  // reads the client delivers: so a request may be made from the handler of a request, which
  // runs on a task of its own, and from any other task, but not from the handler of a
  // notification, which runs on that thread and would wait for itself.
  //
  // The wire methods are public, not protected, because the trait serves both directions: a server
  // *calls* them through the generated proxy, and a client *implements* them to receive them,
  // dispatched by `JsonRpc.serve` — which selects them from generated code outside this class. The
  // named wrappers below remain the calling convention worth reading.
  //
  // An `Lsp.Client` is a *shared* capability: notifications are deliberately multi-producer (the
  // outgoing channel is a multi-producer rim by design, so publishing diagnostics from a task
  // spawned in a handler is legitimate), but scoping still confines it to the serving scope that
  // minted it — a client handle cannot be stashed for use after the session ends.
  trait Client extends anticipation.Durable:

    @rpc
    def `textDocument/publishDiagnostics`
      ( uri: Text, version: Optional[Int], diagnostics: List[Diagnostic] )
    :   Unit

    @rpc
    def `window/showMessage`(`type`: MessageType, message: Text): Unit

    @rpc
    def `window/logMessage`(`type`: MessageType, message: Text): Unit

    @rpc
    def `telemetry/event`(params: Json): Unit

    @rpc
    def `$/logTrace`(message: Text, verbose: Optional[Text]): Unit

    // A `ProgressToken` is a string or integer, and a progress `value` is protocol-specific, so
    // both are passed as raw JSON.
    @rpc
    def `$/progress`(token: Json, value: Json): Unit

    @rpc
    def `$/cancelRequest`(id: Json): Unit

    // The requests. One which the protocol answers with nothing returns the `null` it was
    // answered with, since a method which returns `Unit` is a notification.

    @rpc
    def `window/workDoneProgress/create`(token: Json): Json

    @rpc
    def `client/registerCapability`(registrations: List[Registration]): Json

    // The parameter's name is the protocol's, misspelling and all.
    @rpc
    def `client/unregisterCapability`(unregisterations: List[Unregistration]): Json

    @rpc
    def `workspace/semanticTokens/refresh`(): Json

    @rpc
    def `workspace/inlayHint/refresh`(): Json

    @rpc
    def `workspace/codeLens/refresh`(): Json

    @rpc
    def `workspace/diagnostic/refresh`(): Json

    @rpc
    def `workspace/inlineValue/refresh`(): Json

    @rpc
    def `workspace/applyEdit`(label: Optional[Text], edit: WorkspaceEdit): ApplyWorkspaceEditResult

    @rpc
    def `workspace/configuration`(items: List[ConfigurationItem]): List[Json]

    def publishDiagnostics(uri: Text, diagnostics: List[Diagnostic]): Unit =
      `textDocument/publishDiagnostics`(uri, Unset, diagnostics)

    def showMessage(message: Text): Unit = `window/showMessage`(MessageType.Info, message)
    def logMessage(message: Text): Unit = `window/logMessage`(MessageType.Log, message)
    def telemetry(params: Json): Unit = `telemetry/event`(params)
    def logTrace(message: Text): Unit = `$/logTrace`(message, Unset)
    def progress(token: Json, value: Json): Unit = `$/progress`(token, value)
    def progress(token: Json, value: WorkDoneProgress): Unit = `$/progress`(token, value.in[Json])
    def cancelRequest(id: Json): Unit = `$/cancelRequest`(id)

    // Each request returns when the client has answered it, and raises the client's refusal as
    // an `Lsp.Error`.

    // Has the client make a token, on which progress of work no request asked for is then
    // reported: a build, a test run.
    def createProgress(token: Json)(using Tactic[Lsp.Error]): Unit =
      Lsp.asked(`window/workDoneProgress/create`(token))

    // Claims capabilities, and withdraws them: for what a server can do only once something it
    // relies on has started, and no longer when that has stopped.
    def register(registrations: Registration*)(using Tactic[Lsp.Error]): Unit =
      Lsp.asked(`client/registerCapability`(registrations))

    def unregister(unregistrations: Unregistration*)(using Tactic[Lsp.Error]): Unit =
      Lsp.asked(`client/unregisterCapability`(unregistrations))

    // Has the client ask again for what it shows, when something changed which it did not
    // cause.
    def refreshSemanticTokens()(using Tactic[Lsp.Error]): Unit =
      Lsp.asked(`workspace/semanticTokens/refresh`())

    def refreshInlayHints()(using Tactic[Lsp.Error]): Unit =
      Lsp.asked(`workspace/inlayHint/refresh`())

    def refreshCodeLenses()(using Tactic[Lsp.Error]): Unit =
      Lsp.asked(`workspace/codeLens/refresh`())

    def refreshDiagnostics()(using Tactic[Lsp.Error]): Unit =
      Lsp.asked(`workspace/diagnostic/refresh`())

    def refreshInlineValues()(using Tactic[Lsp.Error]): Unit =
      Lsp.asked(`workspace/inlineValue/refresh`())

    // Has the client apply an edit, as a command which edits must, and says whether it did.
    // Two methods, not one with a default: a call which leaves a default out binds its
    // receiver to a value first, and a client handle read from a workspace may not be bound to
    // one.
    def applyEdit(edit: WorkspaceEdit)(using Tactic[Lsp.Error]): ApplyWorkspaceEditResult =
      Lsp.asked(`workspace/applyEdit`(Unset, edit))

    def applyEdit(edit: WorkspaceEdit, label: Text)(using Tactic[Lsp.Error])
    :   ApplyWorkspaceEditResult =

      Lsp.asked(`workspace/applyEdit`(label, edit))

    // The client's settings for each item, in the items' order; `null` for one it has none
    // for.
    def configuration(items: ConfigurationItem*)(using Tactic[Lsp.Error]): List[Json] =
      Lsp.asked(`workspace/configuration`(items))

  // LspConnection → Lsp.Connection
  // The client's half of a Language Server exchange: the handle an editor — or a proxy — holds on a
  // running server. It is the mirror of `LspSession`, and it is a capability, lent by
  // `Lsp.Server`'s `session` for the duration of a lambda and disposed of afterwards, so it cannot
  // outlive the server it speaks to.
  //
  // Outbound messages are put on the inherited `JsonRpc` channel, which the session's writer drains
  // onto the transport; inbound messages are read by the session's reader and routed here. A
  // request blocks the caller until its response arrives, but never blocks the reader, so several
  // requests may be in flight at once and may be answered out of order. A shared capability: a
  // connection is driven by its writer and reader tasks and by the caller's thread at once, and its
  // state (the outgoing relay, the pending promises) is synchronised.
  class Connection private[exegesis] ()(using Monitor, Diagnostics)
  extends JsonRpc, anticipation.Durable:
    type Origin = Lsp

    // One proxy module per sub-interface, all sharing this instance's outgoing channel. The split
    // mirrors `Lsp.Dispatch`: a single proxy for the whole protocol would inline a codec per method
    // into one class and overflow the JVM constant-pool limit.
    // The connection is confined by its own type and each proxy is a member of it, so sealing the
    // reference the generated modules hold is sound; the macro cannot take a capability-typed
    // splice (as in `LspSession.client0`).
    // [quote-wall] proxy macro cannot take capability-typed splice
    private val channel: JsonRpc = caps.unsafe.unsafeAssumePure(this)

    // The same confinement argument seals each proxy: the generated module's only capabilities
    // are this connection and the Lsp object, both already reachable through the member that
    // holds it, so the pure interface type loses nothing that is not confined here anyway.
    // [quote-wall]
    val lifecycle: Protocol.Lifecycle =
      caps.unsafe.unsafeAssumePure(channel.proxy[Protocol.Lifecycle])
    // [quote-wall]
    val language: Protocol.Language =
      caps.unsafe.unsafeAssumePure(channel.proxy[Protocol.Language])
    // [quote-wall]
    val navigation: Protocol.Navigation =
      caps.unsafe.unsafeAssumePure(channel.proxy[Protocol.Navigation])
    // [quote-wall]
    val editing: Protocol.Editing =
      caps.unsafe.unsafeAssumePure(channel.proxy[Protocol.Editing])
    // [quote-wall]
    val advanced: Protocol.Advanced =
      caps.unsafe.unsafeAssumePure(channel.proxy[Protocol.Advanced])
    // [quote-wall]
    val workspace: Protocol.Workspace =
      caps.unsafe.unsafeAssumePure(channel.proxy[Protocol.Workspace])
    // [quote-wall]
    val resolve: Protocol.Resolve =
      caps.unsafe.unsafeAssumePure(channel.proxy[Protocol.Resolve])

    // A fault the server reports as an error response arrives as a `JsonRpc.Error` carrying the
    // wire code, which is exactly the vocabulary of `Lsp.Error.Reason`; a code outside the standard
    // set is reported as `Internal`, with the server's own message as the detail.
    private def ask[result](block: => result)(using Tactic[Lsp.Error]): result = Lsp.asked(block)

    // The raw seam: sends a message exactly as given, without minting an id or awaiting an answer.
    // A proxy forwards through it, so that the editor's own request ids — and the methods this
    // library does not model — cross unchanged.
    def send(message: Json): Unit = put(message)

    // Lifecycle

    def initialize
      ( root:         Optional[Text]        = Unset,
        name:         Text                  = t"soundness",
        version:      Optional[Text]        = Unset,
        folders:      List[Lsp.Folder]      = Nil,
        capabilities: Json                  = Map[Text, Json]().in[Json] )
      ( using Tactic[Lsp.Error] )
    :   Lsp.InitializeResult =

      ask:
        lifecycle.initialize
          ( processId        = Unset,
            clientInfo       = Lsp.ClientInfo(name, version),
            locale           = Unset,
            rootUri          = root,
            capabilities     = capabilities,
            workspaceFolders = folders )

    def initialized(): Unit = lifecycle.initialized()
    def shutdown()(using Tactic[Lsp.Error]): Unit = ask(lifecycle.shutdown()) yet ()
    def exit(): Unit = lifecycle.exit()

    // Documents

    def open(uri: Text, language0: Text, text: Text, version: Int = 1): Unit =
      lifecycle.`textDocument/didOpen`(Lsp.TextDocumentItem(uri, language0, version, text))

    def edit(uri: Text, version: Int, changes: List[Lsp.TextDocumentContentChangeEvent]): Unit =
      lifecycle.`textDocument/didChange`
        ( Lsp.VersionedTextDocumentIdentifier(uri, version), changes )

    // The whole-document form of `edit`: an unranged change replaces the document's content.
    def replace(uri: Text, version: Int, text: Text): Unit =
      edit(uri, version, List(Lsp.TextDocumentContentChangeEvent(Unset, text)))

    def save(uri: Text, text: Optional[Text] = Unset): Unit =
      lifecycle.`textDocument/didSave`(Lsp.TextDocumentIdentifier(uri), text)

    def close(uri: Text): Unit =
      lifecycle.`textDocument/didClose`(Lsp.TextDocumentIdentifier(uri))

    // Language features

    def hover(uri: Text, position: Lsp.Position)(using Tactic[Lsp.Error]): Optional[Lsp.Hover] =
      ask(language.`textDocument/hover`(Lsp.TextDocumentIdentifier(uri), position))

    def complete
      ( uri: Text, position: Lsp.Position, context: Optional[Lsp.CompletionContext] = Unset )
      ( using Tactic[Lsp.Error] )
    :   Lsp.CompletionList =

      ask(language.`textDocument/completion`(Lsp.TextDocumentIdentifier(uri), position, context))

    // Each navigation gives the places alone; `definitionLinks` and its like give what the
    // server sent, which for a `LocationLink` says more.
    def definition(uri: Text, position: Lsp.Position)(using Tactic[Lsp.Error]): List[Lsp.Location] =
      definitionLinks(uri, position).map(_.location)

    def definitionLinks(uri: Text, position: Lsp.Position)(using Tactic[Lsp.Error])
    :   List[Lsp.Target] =

      ask(language.`textDocument/definition`(Lsp.TextDocumentIdentifier(uri), position))

    def references(uri: Text, position: Lsp.Position, declaration: Boolean = true)
      ( using Tactic[Lsp.Error] )
    :   List[Lsp.Location] =

      ask:
        language.`textDocument/references`
          ( Lsp.TextDocumentIdentifier(uri), position, Lsp.ReferenceContext(declaration) )

    def symbols(uri: Text)(using Tactic[Lsp.Error]): List[Lsp.DocumentSymbol] =
      ask(language.`textDocument/documentSymbol`(Lsp.TextDocumentIdentifier(uri)))

    def format(uri: Text, options: Lsp.FormattingOptions)(using Tactic[Lsp.Error])
    :   List[Lsp.TextEdit] =

      ask(language.`textDocument/formatting`(Lsp.TextDocumentIdentifier(uri), options))

    def rename(uri: Text, position: Lsp.Position, name: Text)(using Tactic[Lsp.Error])
    :   Lsp.WorkspaceEdit =

      ask(language.`textDocument/rename`(Lsp.TextDocumentIdentifier(uri), position, name))

    def codeActions(uri: Text, range: Lsp.Range, context: Lsp.CodeActionContext)
      ( using Tactic[Lsp.Error] )
    :   List[Lsp.CodeAction] =

      ask(language.`textDocument/codeAction`(Lsp.TextDocumentIdentifier(uri), range, context))

    def signatureHelp(uri: Text, position: Lsp.Position)(using Tactic[Lsp.Error])
    :   Optional[Lsp.SignatureHelp] =

      ask(language.`textDocument/signatureHelp`(Lsp.TextDocumentIdentifier(uri), position))

    // Navigation

    def declaration(uri: Text, position: Lsp.Position)(using Tactic[Lsp.Error])
    :   List[Lsp.Location] =

      declarationLinks(uri, position).map(_.location)

    def declarationLinks(uri: Text, position: Lsp.Position)(using Tactic[Lsp.Error])
    :   List[Lsp.Target] =

      ask(navigation.`textDocument/declaration`(Lsp.TextDocumentIdentifier(uri), position))

    def typeDefinition(uri: Text, position: Lsp.Position)(using Tactic[Lsp.Error])
    :   List[Lsp.Location] =

      typeDefinitionLinks(uri, position).map(_.location)

    def typeDefinitionLinks(uri: Text, position: Lsp.Position)(using Tactic[Lsp.Error])
    :   List[Lsp.Target] =

      ask(navigation.`textDocument/typeDefinition`(Lsp.TextDocumentIdentifier(uri), position))

    def implementation(uri: Text, position: Lsp.Position)(using Tactic[Lsp.Error])
    :   List[Lsp.Location] =

      implementationLinks(uri, position).map(_.location)

    def implementationLinks(uri: Text, position: Lsp.Position)(using Tactic[Lsp.Error])
    :   List[Lsp.Target] =

      ask(navigation.`textDocument/implementation`(Lsp.TextDocumentIdentifier(uri), position))

    def highlights(uri: Text, position: Lsp.Position)(using Tactic[Lsp.Error])
    :   List[Lsp.DocumentHighlight] =

      ask(navigation.`textDocument/documentHighlight`(Lsp.TextDocumentIdentifier(uri), position))

    def foldingRanges(uri: Text)(using Tactic[Lsp.Error]): List[Lsp.FoldingRange] =
      ask(navigation.`textDocument/foldingRange`(Lsp.TextDocumentIdentifier(uri)))

    def documentLinks(uri: Text)(using Tactic[Lsp.Error]): List[Lsp.DocumentLink] =
      ask(navigation.`textDocument/documentLink`(Lsp.TextDocumentIdentifier(uri)))

    def codeLenses(uri: Text)(using Tactic[Lsp.Error]): List[Lsp.CodeLens] =
      ask(navigation.`textDocument/codeLens`(Lsp.TextDocumentIdentifier(uri)))

    // Advanced

    def semanticTokens(uri: Text)(using Tactic[Lsp.Error]): Lsp.SemanticTokens =
      ask(advanced.`textDocument/semanticTokens/full`(Lsp.TextDocumentIdentifier(uri)))

    def inlayHints(uri: Text, range: Lsp.Range)(using Tactic[Lsp.Error]): List[Lsp.InlayHint] =
      ask(advanced.`textDocument/inlayHint`(Lsp.TextDocumentIdentifier(uri), range))

    def diagnostics(uri: Text)(using Tactic[Lsp.Error]): Lsp.DocumentDiagnosticReport =
      ask(advanced.`textDocument/diagnostic`(Lsp.TextDocumentIdentifier(uri), Unset, Unset))

    // Workspace

    def search(query: Text)(using Tactic[Lsp.Error]): List[Lsp.WorkspaceSymbol] =
      ask(workspace.`workspace/symbol`(query))

    def workspaceDiagnostics
      ( identifier: Optional[Text] = Unset, previous: List[Lsp.PreviousResultId] = Nil )
      ( using Tactic[Lsp.Error] )
    :   Lsp.WorkspaceDiagnosticReport =

      ask(workspace.`workspace/diagnostic`(identifier, previous))

    def execute(command: Text, arguments: List[Json] = Nil)(using Tactic[Lsp.Error])
    :   Optional[Json] =

      ask(workspace.`workspace/executeCommand`(command, arguments))

    def configure(settings: Json): Unit = workspace.`workspace/didChangeConfiguration`(settings)

  // LspDispatch → Lsp.Dispatch
  // The JSON-RPC dispatch is generated split across one dispatcher per `Lsp` sub-interface, rather
  // than as a single `serve[Lsp]`: `JsonRpc.serve` inlines a schema-carrying codec for every method
  // it covers, so one dispatcher for the whole protocol would overflow the JVM per-class
  // constant-pool limit. Each sub-dispatcher is expanded in its own object, so it compiles into its
  // own small class; `apply` routes an incoming request to the one whose interface declares its
  // method (a JSON-RPC response, which carries no method, is handled by any dispatcher, so the
  // first suffices).
  object Dispatch:
    // A dispatcher holds nothing but what is durable, which is what lets a task which serves
    // a request call it.
    type Served = Json ->{caps.any.only[anticipation.Durable]} Optional[Json]

    private object lifecycleRoute:
      def apply(server: Lsp): Served =
        JsonRpc.serve[Protocol.Lifecycle](server)

    // Materialized here because the `JsonRpc.serve` macro's `Expr.summon` cannot
    // expand jacinta's inline `encodable` given for the opaque `List` alias.
    private given documentSymbolList: (List[Lsp.DocumentSymbol] is Encodable in Json) =
      scala.compiletime.summonInline[List[Lsp.DocumentSymbol] is Encodable in Json]

    private given selectionRangeList: (List[Lsp.SelectionRange] is Encodable in Json) =
      scala.compiletime.summonInline[List[Lsp.SelectionRange] is Encodable in Json]

    private object languageRoute:
      def apply(server: Lsp): Served =
        JsonRpc.serve[Protocol.Language](server)

    private object navigationRoute:
      def apply(server: Lsp): Served =
        JsonRpc.serve[Protocol.Navigation](server)

    private object editingRoute:
      def apply(server: Lsp): Served =
        JsonRpc.serve[Protocol.Editing](server)

    private object advancedRoute:
      def apply(server: Lsp): Served =
        JsonRpc.serve[Protocol.Advanced](server)

    private object workspaceRoute:
      def apply(server: Lsp): Served =
        JsonRpc.serve[Protocol.Workspace](server)

    private object resolveRoute:
      def apply(server: Lsp): Served =
        JsonRpc.serve[Protocol.Resolve](server)

    def apply(server: Lsp): Served =
      import dynamicAccess.dynamicJson

      // Each expansion is bound to a bare local, and the routing is an if-chain over locals
      // rather than a list of tuples: an expected type at the expansion site freshens the opaque
      // `Text` inside the result, and function values in an invariant container hit boxed-capture
      // mismatches under capture checking.
      val lifecycleMethods = JsonRpc.methods[Protocol.Lifecycle]
      val languageMethods = JsonRpc.methods[Protocol.Language]
      val navigationMethods = JsonRpc.methods[Protocol.Navigation]
      val editingMethods = JsonRpc.methods[Protocol.Editing]
      val advancedMethods = JsonRpc.methods[Protocol.Advanced]
      val workspaceMethods = JsonRpc.methods[Protocol.Workspace]
      val resolveMethods = JsonRpc.methods[Protocol.Resolve]

      val lifecycle = lifecycleRoute(server)
      val language = languageRoute(server)
      val navigation = navigationRoute(server)
      val editing = editingRoute(server)
      val advanced = advancedRoute(server)
      val workspace = workspaceRoute(server)
      val resolve = resolveRoute(server)

      json =>
        val method: Optional[Text] = safely(json.method.as[Text])

        // A message with no method is a response, which any dispatcher handles. A request for
        // a method which is not modelled is answered `MethodNotFound`, since its sender is
        // waiting; a notification of one may not be answered, and is dropped.
        method.lay(lifecycle(json)): method =>
          if lifecycleMethods.has(method) then lifecycle(json)
          else if languageMethods.has(method) then language(json)
          else if navigationMethods.has(method) then navigation(json)
          else if editingMethods.has(method) then editing(json)
          else if advancedMethods.has(method) then advanced(json)
          else if workspaceMethods.has(method) then workspace(json)
          else if resolveMethods.has(method) then resolve(json)
          else Lsp.identifier(json).let: id =>
            val reason = Lsp.Error.Reason.MethodNotFound
            JsonRpc.failure(reason.code, t"the method $method is not known to this server", id)

  // LspError → Lsp.Error
  object Error:
    // Each reason carries its JSON-RPC wire code (`code`), alongside the sequential `number` used
    // for the ↯/s.114.1 diagnostic. A fault raised in a handler is converted by `Lsp.listen` into
    // an error response whose `error.code` is the reason's wire code.
    enum Reason(val number: Int, val code: Int) extends Clarification derives Discernible:
      case Parse                extends Reason(1, -32700)
      case InvalidRequest       extends Reason(2, -32600)
      case MethodNotFound       extends Reason(3, -32601)
      case InvalidParams        extends Reason(4, -32602)
      case Internal             extends Reason(5, -32603)
      case ServerNotInitialized extends Reason(6, -32002)
      case RequestCancelled     extends Reason(7, -32800)
      case ContentModified      extends Reason(8, -32801)
      case ServerCancelled      extends Reason(9, -32802)
      case RequestFailed        extends Reason(10, -32803)
      case Unstarted            extends Reason(11, -32000)

    // The inverse of `code`: recovers the reason from an error response's wire code, for a client
    // reading a fault a server sent it. A server may answer with a code outside the standard set —
    // the protocol reserves a range for implementation-defined errors — which is `Unset` here, and
    // reported as `Internal` by the caller.
    def reason(code: Int): Optional[Reason] =
      var found: Optional[Reason] = Unset
      var index: Int = 0

      while index < Reason.values.length do
        val reason = Reason.values(index)
        if reason.code == code then found = reason
        index += 1

      found

    given communicable: Reason is Communicable =
      case Reason.Parse                => m"the message could not be parsed as JSON"
      case Reason.InvalidRequest       => m"the message was not a valid JSON-RPC request"
      case Reason.MethodNotFound       => m"the method name was not recognised by the server"
      case Reason.InvalidParams        => m"the parameters were not valid for the requested method"
      case Reason.Internal             => m"an internal error occurred"
      case Reason.ServerNotInitialized => m"the server has not been initialized"
      case Reason.RequestCancelled     => m"the request was cancelled"
      case Reason.ContentModified      => m"the document content was modified during the request"
      case Reason.ServerCancelled      => m"the request was cancelled by the server"
      case Reason.RequestFailed        => m"the request failed"
      case Reason.Unstarted            => m"the language server could not be started"

  case class Error(reason: Lsp.Error.Reason, details: Optional[Text] = Unset)(using Diagnostics)
  extends fulminate.Error(114, 1, reason.number)(m"the LSP operation failed because $reason"):
    // The message sent to the client in the error response: the given details, or the reason's
    // standard description.
    def response: Text = details.or(reason.communicate.text)

  // LspRegistry → Lsp.Registry
  object Registry:
    // A context-function value adapts to any non-context-function expected type by being applied,
    // so a handler cannot inhabit an `Optional[...]` union directly: the box holds it intact.
    case class Slot[handler](value: handler)

  // The target of the registration combinators, lent to the block given to `Lsp.listen` for its
  // duration, then consumed by the session it configures: registration after the server begins
  // serving is impossible by construction. A mutable class, so the lent reference is exclusive
  // and cannot escape the block; its slots are public vars, which the combinators assign through
  // that reference. The slots are an erased rim (`AnyRef | Null`): a union mentioning a
  // context-function type freshens its capture sets at every adaptation, so the typed boundary is
  // the combinator (whose parameter is the pure handler type — a handler closing over the registry
  // is rejected there) and the session's invocation helpers, which restore the type by cast.
  // Registration completes before serving begins: the session freezes the registry it consumes,
  // and the dispatch loop and whatever tasks it spawns read the slots of an immutable value.
  class Registry private[exegesis] () extends caps.Mutable:
    var ready0: AnyRef | Null = null

    var terminating0: AnyRef | Null = null

    var opened0: AnyRef | Null = null

    var changed0: AnyRef | Null = null

    var saved0: AnyRef | Null = null

    var closed0: AnyRef | Null = null

    var saving0: AnyRef | Null = null

    var savingEdits0: AnyRef | Null = null

    var hover0: AnyRef | Null = null

    var complete0: AnyRef | Null = null

    var completeTriggers0: List[Text] = Nil

    var definition0: AnyRef | Null = null

    var references0: AnyRef | Null = null

    var documentSymbols0: AnyRef | Null = null

    var format0: AnyRef | Null = null

    var rename0: AnyRef | Null = null

    var codeActions0: AnyRef | Null = null

    var signatureHelp0: AnyRef | Null = null

    var signatureHelpTriggers0: List[Text] = Nil

    var declaration0: AnyRef | Null = null

    var typeDefinition0: AnyRef | Null = null

    var implementation0: AnyRef | Null = null

    var documentHighlights0: AnyRef | Null = null

    var foldingRanges0: AnyRef | Null = null

    var selectionRanges0: AnyRef | Null = null

    var documentLinks0: AnyRef | Null = null

    var codeLenses0: AnyRef | Null = null

    var documentColors0: AnyRef | Null = null

    var colorPresentations0: AnyRef | Null = null

    var formatRange0: AnyRef | Null = null

    var formatOnType0: AnyRef | Null = null

    var formatOnTypeFirst0: Optional[Text] = Unset

    var formatOnTypeMore0: List[Text] = Nil

    var prepareRename0: AnyRef | Null = null

    var prepareCallHierarchy0: AnyRef | Null = null

    var incomingCalls0: AnyRef | Null = null

    var outgoingCalls0: AnyRef | Null = null

    var prepareTypeHierarchy0: AnyRef | Null = null

    var supertypes0: AnyRef | Null = null

    var subtypes0: AnyRef | Null = null

    var semanticTokens0: AnyRef | Null = null

    var semanticTokensLegend0: Optional[SemanticTokensLegend] = Unset

    var semanticTokensDelta0: AnyRef | Null = null

    var semanticTokensRange0: AnyRef | Null = null

    var inlayHints0: AnyRef | Null = null

    var inlineValues0: AnyRef | Null = null

    var linkedEditingRange0: AnyRef | Null = null

    var monikers0: AnyRef | Null = null

    var diagnostics0: AnyRef | Null = null
    var workspaceDiagnostics0: AnyRef | Null = null

    var diagnosticOptions0: Optional[DiagnosticOptions] = Unset

    var workspaceSymbols0: AnyRef | Null = null

    var commands0: List[(Text, AnyRef)] = Nil

    // The registered command names, tracked apart from the handlers: the capability derivation
    // and lookup paths must not traverse a list whose element type mentions a context function.
    var commandNames0: List[Text] = Nil

    var configuration0: AnyRef | Null = null

    var watchedFiles0: AnyRef | Null = null

    var foldersChanged0: AnyRef | Null = null

    var creatingFiles0: AnyRef | Null = null

    var createdFiles0: AnyRef | Null = null

    var renamingFiles0: AnyRef | Null = null

    var renamedFiles0: AnyRef | Null = null

    var deletingFiles0: AnyRef | Null = null

    var deletedFiles0: AnyRef | Null = null

    var resolveCompletion0: AnyRef | Null = null

    var resolveCodeAction0: AnyRef | Null = null

    var resolveCodeLens0: AnyRef | Null = null

    var resolveDocumentLink0: AnyRef | Null = null

    var resolveInlayHint0: AnyRef | Null = null

    var resolveWorkspaceSymbol0: AnyRef | Null = null

    var adjust0: Optional[ServerCapabilities -> ServerCapabilities] = Unset
    var negotiate0: AnyRef | Null = null

    private def flag(registered: AnyRef | Null): Optional[Boolean] =
      if registered == null then Unset else true

    private def triggers(list: List[Text]): Optional[List[Text]] =
      if list.nil then Unset else list

    private def commandOptions: Optional[ExecuteCommandOptions] =
      if commandNames0.nil then Unset else ExecuteCommandOptions(commandNames0)

    private def adjusted(derived: ServerCapabilities): ServerCapabilities =
      adjust0.lay(derived)(_(derived))

    // The server capabilities implied by the registrations: each capability is advertised exactly
    // when its handler was registered, so the declaration can never disagree with the
    // implementation. Options a capability needs beyond mere presence were given at registration.
    // The `adjust` escape hatch, if registered, is applied last.
    // What is advertised of pulled diagnostics: the options `diagnostics` was registered with,
    // and the workspace's if `workspaceDiagnostics` was registered, with or without it.
    private def diagnosticOptions: Optional[DiagnosticOptions] =
      val document: Optional[DiagnosticOptions] = flag(diagnostics0).let(_ => diagnosticOptions0)

      if workspaceDiagnostics0 == null then document else
        document.lay(DiagnosticOptions(Unset, false, true))(_.copy(workspaceDiagnostics = true))

    // A file operation is advertised for every file, since a handler was registered for the
    // operation and not for some files.
    private def operation(registered: AnyRef | Null): Optional[FileOperationRegistrationOptions] =
      flag(registered).let: _ =>
        FileOperationRegistrationOptions(List(FileOperationFilter(FileOperationPattern(t"**/*"))))

    private def workspaceCapabilities: Optional[WorkspaceServerCapabilities] =
      val operations: Optional[FileOperationOptions] =
        val options =
          FileOperationOptions
            ( didCreate  = operation(createdFiles0),
              willCreate = operation(creatingFiles0),
              didRename  = operation(renamedFiles0),
              willRename = operation(renamingFiles0),
              didDelete  = operation(deletedFiles0),
              willDelete = operation(deletingFiles0) )

        val any: Boolean =
          options.didCreate.present || options.willCreate.present || options.didRename.present
          || options.willRename.present || options.didDelete.present || options.willDelete.present

        if any then options else Unset

      val folders: Optional[WorkspaceFoldersServerCapabilities] =
        flag(foldersChanged0).let: _ =>
          WorkspaceFoldersServerCapabilities(supported = true, changeNotifications = true)

      if operations.absent && folders.absent then Unset
      else WorkspaceServerCapabilities(folders, operations)

    def capabilities: ServerCapabilities = adjusted:
      ServerCapabilities
        ( textDocumentSync                 = TextDocumentSyncKind.Incremental,
          completionProvider               = flag(complete0).let: _ =>
                                               CompletionOptions
                                                ( triggerCharacters = triggers(completeTriggers0),
                                                  resolveProvider = flag(resolveCompletion0) ),
          hoverProvider                    = flag(hover0),
          definitionProvider               = flag(definition0),
          referencesProvider               = flag(references0),
          documentSymbolProvider           = flag(documentSymbols0),
          documentFormattingProvider       = flag(format0),
          renameProvider                   = flag(rename0),
          renameOptions                    = flag(rename0).let: _ =>
                                               flag(prepareRename0).let: prepare =>
                                                 RenameOptions(prepareProvider = prepare),
          codeActionProvider               = flag(codeActions0),
          codeActionOptions                = flag(codeActions0).let: _ =>
                                               flag(resolveCodeAction0).let: resolve =>
                                                 CodeActionOptions(resolveProvider = resolve),
          signatureHelpProvider            = flag(signatureHelp0).let: _ =>
                                               SignatureHelpOptions
                                                ( triggers(signatureHelpTriggers0) ),
          declarationProvider              = flag(declaration0),
          typeDefinitionProvider          = flag(typeDefinition0),
          implementationProvider           = flag(implementation0),
          documentHighlightProvider        = flag(documentHighlights0),
          foldingRangeProvider             = flag(foldingRanges0),
          selectionRangeProvider           = flag(selectionRanges0),
          colorProvider                    = flag(documentColors0),
          documentRangeFormattingProvider  = flag(formatRange0),
          documentLinkProvider             = flag(documentLinks0).let: _ =>
                                               DocumentLinkOptions(flag(resolveDocumentLink0)),
          codeLensProvider                 = flag(codeLenses0).let: _ =>
                                               CodeLensOptions(flag(resolveCodeLens0)),
          documentOnTypeFormattingProvider = formatOnTypeFirst0.let: first =>
                                               DocumentOnTypeFormattingOptions
                                                ( first, triggers(formatOnTypeMore0) ),
          callHierarchyProvider            = flag(prepareCallHierarchy0),
          typeHierarchyProvider            = flag(prepareTypeHierarchy0),
          semanticTokensProvider           = semanticTokensLegend0.let: legend =>
                                               SemanticTokensOptions
                                                ( legend,
                                                  range = flag(semanticTokensRange0),
                                                  full  = flag(semanticTokens0),
                                                  delta = flag(semanticTokensDelta0) ),
          inlayHintProvider                = flag(inlayHints0),
          inlayHintOptions                 = flag(inlayHints0).let: _ =>
                                               flag(resolveInlayHint0).let: resolve =>
                                                 InlayHintOptions(resolveProvider = resolve),
          inlineValueProvider              = flag(inlineValues0),
          linkedEditingRangeProvider       = flag(linkedEditingRange0),
          monikerProvider                  = flag(monikers0),
          diagnosticProvider               = diagnosticOptions,
          workspaceSymbolProvider          = flag(workspaceSymbols0),
          workspaceSymbolOptions           = flag(workspaceSymbols0).let: _ =>
                                               flag(resolveWorkspaceSymbol0).let: resolve =>
                                                 WorkspaceSymbolOptions(resolveProvider = resolve),
          executeCommandProvider           = commandOptions,
          positionEncoding                 = t"utf-16",
          workspace                        = workspaceCapabilities,
          textDocumentSyncOptions          = TextDocumentSyncOptions
                                               ( openClose         = true,
                                                 change            = TextDocumentSyncKind.Incremental,
                                                 willSave          = flag(saving0),
                                                 willSaveWaitUntil = flag(savingEdits0),
                                                 save              = flag(saved0).let: _ =>
                                                                       SaveOptions() ) )

  // LspProxy → Lsp.Proxy
  object Proxy:
    // A rewriter takes its tactic at each call, from the loop that applies it, so the instance a
    // registry retains holds none; a message it cannot read passes through unchanged.
    trait Rewriter:
      def rewrite(json: Json)(using Tactic[Json.Error]): Json

    // The raw hooks' types, as they are registered. A hook is kept for the life of the session,
    // and runs on the listener and, for `connected`, on a task of its own, so what it captures
    // must be durable: the monitor it awaits an answer under, and neither a tactic nor an
    // exclusive capability.
    type OutboundHook = (Text, Json) ->{caps.any.only[anticipation.Durable]} Transit
    type InboundHook = (Optional[Text], Json) ->{caps.any.only[anticipation.Durable]} Transit
    type ConnectedHook = () ->{caps.any.only[anticipation.Durable]} Unit

    // The session a proxy holds with the server upstream, which `upstream` reads and `run` fills
    // in. A cell, and a parameter of the proxy rather than a slot on it, for two reasons: the
    // listener that carries messages to the hooks is built before the session exists —
    // `Sessional#session` takes the listener, so the listener cannot take the connection — and
    // `run` must not touch the proxy again once registration is over.
    private[exegesis] class Upstream():
      // [registry-lifetime] connection cell lent for session lifetime
      @scala.caps.unsafe.untrackedCaptures
      var connection: Lsp.Connection | Null = null

      // Sealed on the way in and out, as the listener is: the connection is lent for the life of
      // the session, and every hook that reads it here runs within it.
      def open(connection: Lsp.Connection^): Unit =
        // [registry-lifetime]
        this.connection = caps.unsafe.unsafeAssumePure(connection)

      def apply(): Optional[Lsp.Connection] = connection match
        case null                       => Unset
        case connection: Lsp.Connection => connection

    // Runs the proxy: this process serves an editor over its own standard input and output while
    // holding a session with the server it forwards to.
    //
    // The relay is asynchronous in both directions — a message is forwarded as it arrives, and
    // nothing waits for a response — so requests may be in flight in any number and answered in any
    // order, exactly as they would be without a proxy in the middle. Request ids pass through
    // unchanged, so a response returns under the id the editor chose; the id-to-method map exists
    // only so that a response can be given back its type on the way out.
    //
    // The registration block is capture-polymorphic, and the monitor is declared to be among what
    // it captures: a hook that asks the server something of its own needs the monitor to await the
    // answer, and separation checking would otherwise see the block and this method aliasing it.
    def run
      ( upstream: Lsp.Server, observer: Optional[Lsp.Observer^] = Unset )
      ( register: (proxy: Lsp.Proxy^) ?=> Unit )
      ( using stdio: Stdio^, monitor: Monitor^, probate: Probate, working: WorkingDirectory,
              environment: Environment, diagnostics: Diagnostics, lsp: Tactic[Lsp.Error],
              framing: Tactic[Framing.Error], truncation: Tactic[Truncation.Error] )
    :   Unit =

      import Json.jsonEncodableInText

      val session: Upstream = Upstream()
      val proxy: Lsp.Proxy^ = Lsp.Proxy(session)
      register(using proxy)

      // Registration is over, so the rules are read out once, here: everything below closes over
      // these, and not over the registry, which may not be touched again once a value hiding it
      // exists.
      val results: Map[Text, Lsp.Proxy.Rewriter] = proxy.results
      val notices: Map[Text, Lsp.Proxy.Rewriter] = proxy.notices
      // Each read out as the pure function the proxy keeps it as. Nullable rather than
      // `Optional`: a function in a container is capture-polymorphic, and `connected0` is passed
      // to a task rather than called here, which is one adaptation more than an `Optional` of it
      // survives.
      val inbound0: ((Optional[Text], Json) -> Transit) | Null = proxy.inbound0
      val outbound0: ((Text, Json) -> Transit) | Null = proxy.outbound0
      val connected0: (() -> Unit) | Null = proxy.connected0

      // The method each in-flight request named, by the text of its id. An id is matched by its
      // encoded form because the protocol allows either a number or a string, and the proxy neither
      // rewrites nor interprets it.
      val pending: scm.HashMap[Text, Text] = scm.HashMap()

      def downstream(json: Json): Unit =
        val body: Text = json.encode
        observer.or(Lsp.Observer.Silent).sent(body)
        stdio.write(LspTransport.frame(body))
        stdio.out.flush()

      // Everything the server sends is intercepted before the session routes it: a proxy relays
      // messages rather than acting on them, and that includes the responses that no named handler
      // covers. Sealed because the listener writes downstream, and so captures this process's own
      // standard output, which an honest capability type would then hide from the loop below —
      // which writes there too. It is a local of this method, and lives as long as the session.
      // [stdio-readonly] listener writes stdout also written by proxy loop
      given listener: Lsp.Listener = caps.unsafe.unsafeAssumePure(new Lsp.Listener:
        override def intercept(json: Json): Boolean =
          val method: Optional[Text] = Lsp.method(json)
          val id: Optional[Json] = Lsp.identifier(json)

          // A response is retyped by the method it answers, a notification by its own name.
          val answered: Optional[Text] =
            if method.absent then id.let { id => pending.remove(id.encode).optional } else Unset

          // A response the proxy never forwarded a request for, answering under an id of the form
          // `JsonRpc.call` mints, answers a request the proxy asked of its own accord. It is not
          // the editor's to receive, so it is not intercepted: the session routes it to the caller
          // awaiting it. The editor's ids cannot be confused with these, because a request that
          // crossed this proxy was recorded in `pending` above.
          if method.absent && answered.absent && id.let(token(_)).present then false else
            val retyped: Json =
              val typed: Json = answered.lay(json): method =>
                results(method).lay(json)(rewriteResult(json, _))

              method.lay(typed): method =>
                notices(method).lay(typed)(rewriteParams(typed, _))

            if inbound0 == null then downstream(retyped) else
              inbound0.nn(method.or(answered), retyped) match
                case Transit.Forward       => downstream(retyped)
                case Transit.Rewrite(json) => downstream(json)
                case Transit.Drop          => ()
                case Transit.Answer(_)     => ()

            true )

      upstream.session: server ?=>
        // The session is published before a single message crosses, so every hook that runs sees
        // it.
        session.open(server)

        // Started once the editor's `initialized` has been passed on, since a server answers
        // nothing but `initialize` before it has been initialized. On its own task, because it
        // may await what it asks, and the loop below must not wait for it: an editor's next
        // request arrives before a server has answered.
        var startup: (Task[Unit] & Cancellable) | Null = null

        try LspTransport.pump(stdio.in.source[Data], observer.or(Lsp.Observer.Silent)): message =>
          safely(message.as[Json]).let: json =>
            Lsp.method(json).let: method =>
              val id: Optional[Json] = Lsp.identifier(json)

              def forward(message: Json): Unit =
                id.let: id => pending(id.encode) = method
                server.send(message)

                if connected0 != null && startup == null && method == t"initialized"
                then startup = async(relent(connected0.nn()))

              if outbound0 == null then forward(json) else
                outbound0.nn(method, json) match
                  case Transit.Forward       => forward(json)
                  case Transit.Rewrite(json) => forward(json)
                  case Transit.Drop          => ()

                  // Answered here, so the server never sees the request and never answers it.
                  case Transit.Answer(result) =>
                    id.let: id => downstream(JsonRpc.Response("2.0", result, id).in[Json])

        finally if startup != null then startup.nn.cancel()

    // The `result` member of a response, rewritten in place. A response carrying an `error` is left
    // alone: a fault is not a payload, and a rewriter typed for the payload could not read it.
    private def rewriteResult(json: Json, rewrite: Lsp.Proxy.Rewriter): Json =
      import dynamicAccess.dynamicJson

      safely[Json.Error]:
        val result = json.result
        val rewritten = rewrite.rewrite(result)
        Map(t"jsonrpc" -> t"2.0".in[Json], t"result" -> rewritten, t"id" -> json.id).in[Json]

      . or(json)

    // The `params` of a notification or of a request the server made of its client, rewritten.
    private def rewriteParams(json: Json, rewrite: Lsp.Proxy.Rewriter): Json =
      import dynamicAccess.dynamicJson

      safely[Json.Error]:
        val method: Json = json.method
        val params: Json = rewrite.rewrite(json.params)

        // Rebuilt rather than amended in place: a notification carries no id, and a request the
        // server made of its client must keep the one it chose.
        Lsp.identifier(json).lay:
          Map(t"jsonrpc" -> t"2.0".in[Json], t"method" -> method, t"params" -> params).in[Json]

        . apply: id =>
            Map
              ( t"jsonrpc" -> t"2.0".in[Json],
                t"method"  -> method,
                t"params"  -> params,
                t"id"      -> id )

            . in[Json]

      . or(json)

    // The id of a message, if the peer chose a string for it: the form `JsonRpc.call` mints, and so
    // the form a response to a request the proxy made itself comes back under.
    private def token(id: Json): Optional[Text] = safely(id.as[Text])

  // The target of the proxy's registration combinators, lent to the block given to `Lsp.proxy` for
  // its duration. A mutable class, so the lent reference is exclusive and cannot escape the block;
  // its slots are public vars, as `Lsp.Registry`'s are, which the combinators assign through that
  // reference.
  //
  // Two layers of interception live here. The typed rewriters — `hover`, `capabilities`, and the
  // rest — are keyed by method and act on a decoded payload; the raw hooks act on whole messages,
  // including methods this library does not model. What neither covers is forwarded byte for byte.
  //
  // The session with the server upstream comes in with the proxy, and goes back out through
  // `upstream`: a rewriter or a hook is registered before the session exists, but runs while it
  // does, so a proxy may ask the server something the editor never asked for.
  //
  // The session cell is public in the binary so that `upstream`, which is inline, reads it as
  // the field it is and not through an accessor: a hook which asks the server something then
  // captures the cell, which is pure, and not the proxy it is stored in.
  class Proxy private[exegesis]
    ( @scala.annotation.publicInBinary private[exegesis] val session: Lsp.Proxy.Upstream )
  extends caps.Mutable:
    // The rewriters, by method, in registries which only this proxy holds: a rewriter is
    // registered through `result` and `notice`, which are `update` methods and need the
    // exclusive reference, and `results` and `notices` each return a copy which no later
    // registration changes.
    private val results0: proscenium.Registry[Text, Lsp.Proxy.Rewriter]^ =
      proscenium.Registry()

    private val notices0: proscenium.Registry[Text, Lsp.Proxy.Rewriter]^ =
      proscenium.Registry()

    def results: Map[Text, Lsp.Proxy.Rewriter] = results0.snapshot()
    def notices: Map[Text, Lsp.Proxy.Rewriter] = notices0.snapshot()

    update def result(method: Text)(rewriter: Lsp.Proxy.Rewriter): Unit =
      results0.put(method, rewriter)

    update def notice(method: Text)(rewriter: Lsp.Proxy.Rewriter): Unit =
      notices0.put(method, rewriter)

    // The whole-message hooks. Each is registered through an `update` method whose parameter
    // says what a hook may capture, and is kept as a pure function: a field's capture set names
    // what the proxy was made with, so it can take nothing registered afterwards, and only a
    // capture parameter on the proxy could say otherwise. What is sealed is durable by the
    // parameter's type, and the proxy does not outlive the `Lsp.proxy` call which lent it.
    private var outbound0: ((Text, Json) -> Transit) | Null = null
    private var inbound0: ((Optional[Text], Json) -> Transit) | Null = null
    private var connected0: (() -> Unit) | Null = null

    update def outbound(hook: Lsp.Proxy.OutboundHook): Unit =
      // [registry-lifetime] only durable capabilities, kept for the session
      outbound0 = caps.unsafe.unsafeAssumePure(hook)

    update def inbound(hook: Lsp.Proxy.InboundHook): Unit =
      // [registry-lifetime] only durable capabilities, kept for the session
      inbound0 = caps.unsafe.unsafeAssumePure(hook)

    update def connected(hook: Lsp.Proxy.ConnectedHook): Unit =
      // [registry-lifetime] only durable capabilities, kept for the session
      connected0 = caps.unsafe.unsafeAssumePure(hook)

  // The Language Server Protocol request/notification surface. It is split into several
  // sub-traits purely so that each can be compiled into its own JSON-RPC dispatcher class:
  // `JsonRpc.serve` inlines a schema-carrying codec for every method it covers, so a single
  // dispatcher for the whole protocol would overflow the JVM per-class constant-pool limit.
  // `LspServer.dispatcher` routes each request to the sub-dispatcher whose interface declares its
  // method (see `JsonRpc.methods`).
  object Protocol:
    trait Lifecycle:

      @rpc
      def initialize
        ( processId:        Optional[Int],
          clientInfo:       Optional[Lsp.ClientInfo],
          locale:           Optional[Text],
          rootUri:          Optional[Text],
          capabilities:     Json,
          workspaceFolders: Optional[List[Lsp.Folder]] )
      :   Lsp.InitializeResult

      @rpc
      def initialized(): Unit

      @rpc
      def shutdown(): Json

      @rpc
      def exit(): Unit

      @rpc
      def `textDocument/didOpen`(textDocument: Lsp.TextDocumentItem): Unit

      @rpc
      def `textDocument/didChange`
        ( textDocument:   Lsp.VersionedTextDocumentIdentifier,
          contentChanges: List[Lsp.TextDocumentContentChangeEvent] )
      :   Unit

      @rpc
      def `textDocument/didSave`
        ( textDocument: Lsp.TextDocumentIdentifier, text: Optional[Text] )
      :   Unit

      @rpc
      def `textDocument/didClose`(textDocument: Lsp.TextDocumentIdentifier): Unit

    trait Language:

      @rpc
      def `textDocument/completion`
        ( textDocument: Lsp.TextDocumentIdentifier,
          position:     Lsp.Position,
          context:      Optional[Lsp.CompletionContext] )
      :   Lsp.CompletionList

      @rpc
      def `textDocument/hover`(textDocument: Lsp.TextDocumentIdentifier, position: Lsp.Position)
      :   Optional[Lsp.Hover]

      @rpc
      def `textDocument/definition`
        ( textDocument: Lsp.TextDocumentIdentifier, position: Lsp.Position )
      :   List[Lsp.Target]

      @rpc
      def `textDocument/references`
        ( textDocument: Lsp.TextDocumentIdentifier,
          position:     Lsp.Position,
          context:      Lsp.ReferenceContext )
      :   List[Lsp.Location]

      @rpc
      def `textDocument/documentSymbol`(textDocument: Lsp.TextDocumentIdentifier)
      :   List[Lsp.DocumentSymbol]

      @rpc
      def `textDocument/formatting`
        ( textDocument: Lsp.TextDocumentIdentifier, options: Lsp.FormattingOptions )
      :   List[Lsp.TextEdit]

      @rpc
      def `textDocument/rename`
        ( textDocument: Lsp.TextDocumentIdentifier, position: Lsp.Position, newName: Text )
      :   Lsp.WorkspaceEdit

      @rpc
      def `textDocument/codeAction`
        ( textDocument: Lsp.TextDocumentIdentifier,
          range:        Lsp.Range,
          context:      Lsp.CodeActionContext )
      :   List[Lsp.CodeAction]

      @rpc
      def `textDocument/signatureHelp`
        ( textDocument: Lsp.TextDocumentIdentifier, position: Lsp.Position )
      :   Optional[Lsp.SignatureHelp]

    trait Navigation:

      @rpc
      def `textDocument/declaration`
        ( textDocument: Lsp.TextDocumentIdentifier, position: Lsp.Position )
      :   List[Lsp.Target]

      @rpc
      def `textDocument/typeDefinition`
        ( textDocument: Lsp.TextDocumentIdentifier, position: Lsp.Position )
      :   List[Lsp.Target]

      @rpc
      def `textDocument/implementation`
        ( textDocument: Lsp.TextDocumentIdentifier, position: Lsp.Position )
      :   List[Lsp.Target]

      @rpc
      def `textDocument/documentHighlight`
        ( textDocument: Lsp.TextDocumentIdentifier, position: Lsp.Position )
      :   List[Lsp.DocumentHighlight]

      @rpc
      def `textDocument/foldingRange`(textDocument: Lsp.TextDocumentIdentifier)
      :   List[Lsp.FoldingRange]

      @rpc
      def `textDocument/selectionRange`
        ( textDocument: Lsp.TextDocumentIdentifier, positions: List[Lsp.Position] )
      :   List[Lsp.SelectionRange]

      @rpc
      def `textDocument/documentLink`(textDocument: Lsp.TextDocumentIdentifier)
      :   List[Lsp.DocumentLink]

      @rpc
      def `textDocument/codeLens`(textDocument: Lsp.TextDocumentIdentifier): List[Lsp.CodeLens]

      @rpc
      def `textDocument/documentColor`(textDocument: Lsp.TextDocumentIdentifier)
      :   List[Lsp.ColorInformation]

      @rpc
      def `textDocument/colorPresentation`
        ( textDocument: Lsp.TextDocumentIdentifier, color: Lsp.Color, range: Lsp.Range )
      :   List[Lsp.ColorPresentation]

    trait Editing:

      @rpc
      def `textDocument/rangeFormatting`
        ( textDocument: Lsp.TextDocumentIdentifier,
          range:        Lsp.Range,
          options:      Lsp.FormattingOptions )
      :   List[Lsp.TextEdit]

      @rpc
      def `textDocument/onTypeFormatting`
        ( textDocument: Lsp.TextDocumentIdentifier,
          position:     Lsp.Position,
          ch:           Text,
          options:      Lsp.FormattingOptions )
      :   List[Lsp.TextEdit]

      @rpc
      def `textDocument/prepareRename`
        ( textDocument: Lsp.TextDocumentIdentifier, position: Lsp.Position )
      :   Optional[Lsp.Range]

      @rpc
      def `textDocument/willSave`
        ( textDocument: Lsp.TextDocumentIdentifier, reason: Lsp.TextDocumentSaveReason )
      :   Unit

      @rpc
      def `textDocument/willSaveWaitUntil`
        ( textDocument: Lsp.TextDocumentIdentifier, reason: Lsp.TextDocumentSaveReason )
      :   List[Lsp.TextEdit]

      @rpc
      def `textDocument/prepareCallHierarchy`
        ( textDocument: Lsp.TextDocumentIdentifier, position: Lsp.Position )
      :   List[Lsp.CallHierarchyItem]

      @rpc
      def `callHierarchy/incomingCalls`(item: Lsp.CallHierarchyItem)
      :   List[Lsp.CallHierarchyIncomingCall]

      @rpc
      def `callHierarchy/outgoingCalls`(item: Lsp.CallHierarchyItem)
      :   List[Lsp.CallHierarchyOutgoingCall]

      @rpc
      def `textDocument/prepareTypeHierarchy`
        ( textDocument: Lsp.TextDocumentIdentifier, position: Lsp.Position )
      :   List[Lsp.TypeHierarchyItem]

      @rpc
      def `typeHierarchy/supertypes`(item: Lsp.TypeHierarchyItem): List[Lsp.TypeHierarchyItem]

      @rpc
      def `typeHierarchy/subtypes`(item: Lsp.TypeHierarchyItem): List[Lsp.TypeHierarchyItem]

    trait Advanced:

      @rpc
      def `textDocument/semanticTokens/full`(textDocument: Lsp.TextDocumentIdentifier)
      :   Lsp.SemanticTokens

      @rpc
      def `textDocument/semanticTokens/full/delta`
        ( textDocument: Lsp.TextDocumentIdentifier, previousResultId: Text )
      :   Lsp.SemanticTokensDelta

      @rpc
      def `textDocument/semanticTokens/range`
        ( textDocument: Lsp.TextDocumentIdentifier, range: Lsp.Range )
      :   Lsp.SemanticTokens

      @rpc
      def `textDocument/inlayHint`(textDocument: Lsp.TextDocumentIdentifier, range: Lsp.Range)
      :   List[Lsp.InlayHint]

      @rpc
      def `textDocument/inlineValue`
        ( textDocument: Lsp.TextDocumentIdentifier,
          range:        Lsp.Range,
          context:      Lsp.InlineValueContext )
      :   List[Lsp.InlineValue]

      @rpc
      def `textDocument/linkedEditingRange`
        ( textDocument: Lsp.TextDocumentIdentifier, position: Lsp.Position )
      :   Optional[Lsp.LinkedEditingRanges]

      @rpc
      def `textDocument/moniker`(textDocument: Lsp.TextDocumentIdentifier, position: Lsp.Position)
      :   List[Lsp.Moniker]

      @rpc
      def `textDocument/diagnostic`
        ( textDocument:     Lsp.TextDocumentIdentifier,
          identifier:       Optional[Text],
          previousResultId: Optional[Text] )
      :   Lsp.DocumentDiagnosticReport

    trait Workspace:

      @rpc
      def `workspace/symbol`(query: Text): List[Lsp.WorkspaceSymbol]

      @rpc
      def `workspace/diagnostic`
        ( identifier: Optional[Text], previousResultIds: List[Lsp.PreviousResultId] )
      :   Lsp.WorkspaceDiagnosticReport

      @rpc
      def `workspace/executeCommand`(command: Text, arguments: Optional[List[Json]]): Optional[Json]

      @rpc
      def `workspace/didChangeConfiguration`(settings: Json): Unit

      @rpc
      def `workspace/didChangeWatchedFiles`(changes: List[Lsp.FileEvent]): Unit

      @rpc
      def `workspace/didChangeWorkspaceFolders`(event: Lsp.WorkspaceFoldersChangeEvent): Unit

      @rpc
      def `workspace/willCreateFiles`(files: List[Lsp.FileCreate]): Optional[Lsp.WorkspaceEdit]

      @rpc
      def `workspace/didCreateFiles`(files: List[Lsp.FileCreate]): Unit

      @rpc
      def `workspace/willRenameFiles`(files: List[Lsp.FileRename]): Optional[Lsp.WorkspaceEdit]

      @rpc
      def `workspace/didRenameFiles`(files: List[Lsp.FileRename]): Unit

      @rpc
      def `workspace/willDeleteFiles`(files: List[Lsp.FileDelete]): Optional[Lsp.WorkspaceEdit]

      @rpc
      def `workspace/didDeleteFiles`(files: List[Lsp.FileDelete]): Unit

      @rpc
      def `$/setTrace`(value: Text): Unit

    // The `*/resolve` requests: the client sends back an item it received earlier for the server to
    // fill in lazily-computed fields. Their wire `params` is the bare item, not a `params` object
    // with named fields, so each parameter is marked `@bare` (see `obligatory.bare`).
    trait Resolve:

      @rpc
      def `completionItem/resolve`(@bare item: Lsp.CompletionItem): Lsp.CompletionItem

      @rpc
      def `codeAction/resolve`(@bare codeAction: Lsp.CodeAction): Lsp.CodeAction

      @rpc
      def `codeLens/resolve`(@bare codeLens: Lsp.CodeLens): Lsp.CodeLens

      @rpc
      def `documentLink/resolve`(@bare documentLink: Lsp.DocumentLink): Lsp.DocumentLink

      @rpc
      def `inlayHint/resolve`(@bare inlayHint: Lsp.InlayHint): Lsp.InlayHint

      @rpc
      def `workspaceSymbol/resolve`(@bare workspaceSymbol: Lsp.WorkspaceSymbol): Lsp.WorkspaceSymbol

// The full protocol: the union of every sub-interface, fixing `Origin` to `Lsp.Client`. `LspServer`
// implements this; `LspServer.dispatcher` serves each sub-interface separately, routing by method.
//
// `JsonRpc` is mixed in here rather than into each sub-interface, because a sub-interface is also
// the *caller's* view of the protocol: `JsonRpc.proxy` builds a module implementing it, and a
// module cannot inherit `JsonRpc`'s abstract `Origin`. Serving is unaffected — `JsonRpc.serve`
// takes the implementation as an argument, and an `Lsp` conforms to each part.
trait Lsp
extends Lsp.Protocol.Lifecycle,
  Lsp.Protocol.Language,
  Lsp.Protocol.Navigation,
  Lsp.Protocol.Editing,
  Lsp.Protocol.Advanced,
  Lsp.Protocol.Workspace,
  Lsp.Protocol.Resolve,
  JsonRpc:
  type Origin = Lsp.Client
