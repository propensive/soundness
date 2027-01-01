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
package sibylline

import soundness.*

import logging.silentLogging
import strategies.throwUnsafely

// The session and its in-flight streamed response are capabilities scoped to the block a
// provider's `session` lends them to; capture checking prevents either being retained beyond
// it, while pure values — replies, messages, usage — may leave freely.
object CaptureTests extends Suite("llm-capture", m"Confinement tests"):
  def run(): Unit =
    test(m"the session cannot be stashed in an outer variable"):
      demilitarize:
        def attempt(using session: Llm.Session^): Unit =
          var stash: () => Llm.Reply = () => Scripted.reply("")
          stash = () => session.ask("late")
          ()
    . assert(!_.nil)

    test(m"a streamed response cannot be stashed in an outer variable"):
      demilitarize:
        def attempt(using session: Llm.Session^): Unit =
          var stash: () => Unit = () => ()
          val response = session.stream("go")
          stash = () => response.reply().unit
          ()
    . assert(!_.nil)

    test(m"a pure reply may leave the session block"):
      demilitarize:
        def attempt(using session: Llm.Session^): Llm.Reply =
          session.ask("fine")
    . assert(_.nil)

    test(m"the history snapshot may leave the session block"):
      demilitarize:
        def attempt(using session: Llm.Session^): List[Llm.Message] =
          session.history
    . assert(_.nil)

    // The block's own result is the other way out of a session (#2459). Each provider's
    // `Sessional` is checked, since each declares its own `Result`; the HTTP backend is a
    // parameter, so that these units need nothing from the suite's other files.
    test(m"the session cannot be a block's result: Anthropic"):
      demilitarize:
        import internetAccess.online, errorDiagnostics.stackTracesDiagnostics
        def attempt(provider: Anthropic)(using Http.Backend): Unit =
          val escaped = provider.session(llm)
          escaped.ask("late").unit
      . map(_.message)
    . assert(_.exists { (message: Text) => message.contains("outlives its scope") })

    test(m"a closure over the session cannot leave: Anthropic"):
      demilitarize:
        import internetAccess.online, errorDiagnostics.stackTracesDiagnostics
        def attempt(provider: Anthropic)(using Http.Backend): () => Llm.Reply =
          provider.session(() => llm.ask("late"))
      . map(_.message)
    . assert(_.exists { (message: Text) => message.contains("outlives its scope") })

    test(m"a streamed response cannot be a result: Anthropic"):
      demilitarize:
        import internetAccess.online, errorDiagnostics.stackTracesDiagnostics
        def attempt(provider: Anthropic)(using Http.Backend): Unit =
          val escaped = provider.session(llm.stream("go"))
          escaped.reply().unit
      . map(_.message)
    . assert(_.exists { (message: Text) => message.contains("outlives its scope") })

    test(m"a pure reply may be a block's result: Anthropic"):
      demilitarize:
        import internetAccess.online, errorDiagnostics.stackTracesDiagnostics
        def attempt(provider: Anthropic)(using Http.Backend): Llm.Reply =
          provider.session(llm.ask("fine"))
    . assert(_.nil)

    test(m"the session cannot be a block's result: OpenAI"):
      demilitarize:
        import internetAccess.online, errorDiagnostics.stackTracesDiagnostics
        def attempt(provider: OpenAI)(using Http.Backend): Unit =
          val escaped = provider.session(llm)
          escaped.ask("late").unit
      . map(_.message)
    . assert(_.exists { (message: Text) => message.contains("outlives its scope") })

    test(m"a closure over the session cannot leave: OpenAI"):
      demilitarize:
        import internetAccess.online, errorDiagnostics.stackTracesDiagnostics
        def attempt(provider: OpenAI)(using Http.Backend): () => Llm.Reply =
          provider.session(() => llm.ask("late"))
      . map(_.message)
    . assert(_.exists { (message: Text) => message.contains("outlives its scope") })

    test(m"a streamed response cannot be a result: OpenAI"):
      demilitarize:
        import internetAccess.online, errorDiagnostics.stackTracesDiagnostics
        def attempt(provider: OpenAI)(using Http.Backend): Unit =
          val escaped = provider.session(llm.stream("go"))
          escaped.reply().unit
      . map(_.message)
    . assert(_.exists { (message: Text) => message.contains("outlives its scope") })

    test(m"a pure reply may be a block's result: OpenAI"):
      demilitarize:
        import internetAccess.online, errorDiagnostics.stackTracesDiagnostics
        def attempt(provider: OpenAI)(using Http.Backend): Llm.Reply =
          provider.session(llm.ask("fine"))
    . assert(_.nil)

    test(m"the session cannot be a block's result: OpenAI Responses"):
      demilitarize:
        import internetAccess.online, errorDiagnostics.stackTracesDiagnostics
        def attempt(provider: OpenAI.Responses)(using Http.Backend): Unit =
          val escaped = provider.session(llm)
          escaped.ask("late").unit
      . map(_.message)
    . assert(_.exists { (message: Text) => message.contains("outlives its scope") })

    test(m"a closure over the session cannot leave: OpenAI Responses"):
      demilitarize:
        import internetAccess.online, errorDiagnostics.stackTracesDiagnostics
        def attempt(provider: OpenAI.Responses)(using Http.Backend): () => Llm.Reply =
          provider.session(() => llm.ask("late"))
      . map(_.message)
    . assert(_.exists { (message: Text) => message.contains("outlives its scope") })

    test(m"a streamed response cannot be a result: OpenAI Responses"):
      demilitarize:
        import internetAccess.online, errorDiagnostics.stackTracesDiagnostics
        def attempt(provider: OpenAI.Responses)(using Http.Backend): Unit =
          val escaped = provider.session(llm.stream("go"))
          escaped.reply().unit
      . map(_.message)
    . assert(_.exists { (message: Text) => message.contains("outlives its scope") })

    test(m"a pure reply may be a block's result: OpenAI Responses"):
      demilitarize:
        import internetAccess.online, errorDiagnostics.stackTracesDiagnostics
        def attempt(provider: OpenAI.Responses)(using Http.Backend): Llm.Reply =
          provider.session(llm.ask("fine"))
    . assert(_.nil)

    test(m"the session cannot be a block's result: Gemini"):
      demilitarize:
        import internetAccess.online, errorDiagnostics.stackTracesDiagnostics
        def attempt(provider: Gemini)(using Http.Backend): Unit =
          val escaped = provider.session(llm)
          escaped.ask("late").unit
      . map(_.message)
    . assert(_.exists { (message: Text) => message.contains("outlives its scope") })

    test(m"a closure over the session cannot leave: Gemini"):
      demilitarize:
        import internetAccess.online, errorDiagnostics.stackTracesDiagnostics
        def attempt(provider: Gemini)(using Http.Backend): () => Llm.Reply =
          provider.session(() => llm.ask("late"))
      . map(_.message)
    . assert(_.exists { (message: Text) => message.contains("outlives its scope") })

    test(m"a streamed response cannot be a result: Gemini"):
      demilitarize:
        import internetAccess.online, errorDiagnostics.stackTracesDiagnostics
        def attempt(provider: Gemini)(using Http.Backend): Unit =
          val escaped = provider.session(llm.stream("go"))
          escaped.reply().unit
      . map(_.message)
    . assert(_.exists { (message: Text) => message.contains("outlives its scope") })

    test(m"a pure reply may be a block's result: Gemini"):
      demilitarize:
        import internetAccess.online, errorDiagnostics.stackTracesDiagnostics
        def attempt(provider: Gemini)(using Http.Backend): Llm.Reply =
          provider.session(llm.ask("fine"))
    . assert(_.nil)
