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

import anticipation.*
import gossamer.*
import jacinta.*
import vacuous.*

// Adapts an `Lsp.Listener` — whose methods are named for what they mean — to the wire methods
// `JsonRpc.serve` dispatches. `Lsp.Client` is the server-to-client half of the protocol written for
// the server that *calls* it; this is the client that *receives* it. Keeping the two apart leaves
// `Lsp.Client`'s named wrappers free to read as the calling convention they are.
private[exegesis] class LspInbound(listener: Lsp.Listener) extends Lsp.Client:
  import Lsp.*

  def `textDocument/publishDiagnostics`
    ( uri: Text, version: Optional[Int], diagnostics: List[Diagnostic] )
  :   Unit =

    listener.diagnostics(uri, version, diagnostics)

  def `window/showMessage`(`type`: MessageType, message: Text): Unit =
    listener.message(`type`, message)

  def `window/logMessage`(`type`: MessageType, message: Text): Unit =
    listener.log(`type`, message)

  def `telemetry/event`(params: Json): Unit = listener.telemetry(params)
  def `$/logTrace`(message: Text, verbose: Optional[Text]): Unit = listener.trace(message)
  def `$/progress`(token: Json, value: Json): Unit = listener.progress(token, value)
  def `$/cancelRequest`(id: Json): Unit = listener.cancel(id)

  // A request which the protocol answers with nothing is answered `null`, when the listener
  // has returned.
  private def done(action: Unit): Json = ().in[Json]

  def `window/workDoneProgress/create`(token: Json): Json = done(listener.createProgress(token))

  def `client/registerCapability`(registrations: List[Registration]): Json =
    done(listener.register(registrations))

  def `client/unregisterCapability`(unregisterations: List[Unregistration]): Json =
    done(listener.unregister(unregisterations))

  def `workspace/semanticTokens/refresh`(): Json = done(listener.refresh(t"semanticTokens"))
  def `workspace/inlayHint/refresh`(): Json = done(listener.refresh(t"inlayHint"))
  def `workspace/codeLens/refresh`(): Json = done(listener.refresh(t"codeLens"))
  def `workspace/diagnostic/refresh`(): Json = done(listener.refresh(t"diagnostic"))
  def `workspace/inlineValue/refresh`(): Json = done(listener.refresh(t"inlineValue"))

  def `workspace/applyEdit`(label: Optional[Text], edit: WorkspaceEdit): ApplyWorkspaceEditResult =
    listener.applyEdit(label, edit)

  def `workspace/configuration`(items: List[ConfigurationItem]): List[Json] =
    listener.configuration(items)
