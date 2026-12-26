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

import soundness.*

import strategies.throwUnsafely

// The handles lent to a handler — the document, the workspace and the client reached through
// it — are capabilities scoped to one dispatch; capture checking prevents any of them (or the
// registry lent to the registration block) being retained beyond its scope.
object CaptureTests extends Suite("lsp-capture", m"Handle confinement tests"):

  def run(): Unit =
    test(m"the document cannot be stashed in an outer variable"):
      demilitarize:
        def attempt(using registry: Lsp.Registry^): Unit =
          var stash: () => Text = () => t""

          hover:
            stash = () => document.text
            Unset

          ()
    . assert(!_.nil)

    test(m"the client cannot be stashed in an outer variable"):
      demilitarize:
        def attempt(using registry: Lsp.Registry^): Unit =
          var stash: () => Unit = () => ()

          opened:
            stash = () => client.logMessage(t"late")

          ()
    . assert(!_.nil)

    test(m"the workspace handle cannot be stashed in an outer variable"):
      demilitarize:
        def attempt(using registry: Lsp.Registry^): Unit =
          var stash: () => List[Text] = () => Nil

          opened:
            stash = () => workspace.documents

          ()
    . assert(!_.nil)

    test(m"the registry cannot escape the registration block"):
      demilitarize:
        def attempt()(using Stdio, Monitor, Probate): Optional[Lsp.Registry] =
          var stash: Optional[Lsp.Registry] = Unset
          Lsp.listen(t"escape"):
            stash = summon[Lsp.Registry]
          stash
    . assert(!_.nil)

    // A pure snapshot taken from a handle may escape by design: only the handle is confined.
    test(m"a pure text snapshot may leave the handler"):
      demilitarize:
        import Lsp.*
        def attempt(using registry: Lsp.Registry^): Unit =
          var stash: Text = t""

          opened:
            stash = document.text

          ()
    . assert(_.nil)

    // A proxy's rewriters are registered through `update` methods, which a reference that is
    // not exclusive cannot call, and are read as a copy which later registration leaves alone.
    test(m"a rewriter cannot be registered through a shared proxy"):
      demilitarize:
        def attempt(proxy: Lsp.Proxy): Unit =
          proxy.result(t"textDocument/hover"):
            new Lsp.Proxy.Rewriter:
              def rewrite(json: Json)(using Tactic[Json.Error]): Json = json
    . assert(!_.nil)

    test(m"a rewriter is registered through the proxy it is lent"):
      demilitarize:
        def attempt(using proxy: Lsp.Proxy^): Unit =
          rewrite.result(t"textDocument/hover")(json => json)
      . map(_.message)
    . assert(_ == Nil)

    test(m"the rewriters read from a proxy are not a mutable map"):
      demilitarize:
        def attempt(using proxy: Lsp.Proxy^): Unit =
          proxy.results(t"textDocument/hover") = new Lsp.Proxy.Rewriter:
            def rewrite(json: Json)(using Tactic[Json.Error]): Json = json
    . assert(!_.nil)

    // A hook is kept for the life of the session and run from the listener and from a task, so
    // it may capture what is durable — the monitor it awaits an answer under — and nothing which
    // belongs to the scope that registered it.
    test(m"a hook which captures the monitor is registered"):
      demilitarize:
        def attempt(using proxy: Lsp.Proxy^, monitor: Monitor): Unit =
          rewrite.outbound: (method, message) =>
            val supervisor: Monitor = monitor
            Lsp.Transit.Forward
      . map(_.message)
    . assert(_ == Nil)

    // `upstream` reads the session cell out of the proxy, which is a pure value: asking the
    // server something does not make the hook capture the proxy it is stored in.
    test(m"a hook which asks the server upstream is registered"):
      demilitarize:
        def attempt(using proxy: Lsp.Proxy^, monitor: Monitor): Unit =
          rewrite.outbound: (method, message) =>
            Lsp.Transit.Answer(safely(upstream.execute(t"build")).or(t"none".in[Json]))
      . map(_.message)
    . assert(_ == Nil)

    test(m"a hook which captures a tactic is not registered"):
      demilitarize:
        def attempt(tactic: Tactic[Json.Error])(using proxy: Lsp.Proxy^): Unit =
          rewrite.outbound: (method, message) =>
            tactic.certify()
            Lsp.Transit.Forward
    . assert(!_.nil)

    test(m"a hook which captures an exclusive capability is not registered"):
      demilitarize:
        def attempt(other: Lsp.Proxy^)(using proxy: Lsp.Proxy^): Unit =
          rewrite.connected:
            other.result(t"textDocument/hover"):
              new Lsp.Proxy.Rewriter:
                def rewrite(json: Json)(using Tactic[Json.Error]): Json = json
    . assert(!_.nil)
