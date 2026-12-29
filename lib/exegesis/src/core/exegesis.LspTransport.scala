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
import contingency.*
import gossamer.*
import hieroglyph.*
import obligatory.*
import prepositional.*
import zephyrine.*

// The framing shared by both roles. A Language Server exchange is `Content-Length`-framed JSON-RPC
// over a byte channel, and the framing is symmetrical: a server reads what a client writes, and a
// client reads what a server writes. Only the endpoints differ — standard input and output for a
// server, a subprocess's pipes or a stream pair for a client — so the framing lives here and each
// role supplies its own channel.
private[exegesis] object LspTransport:
  // A message with its header. The body is encoded twice — once to measure it, once to write it —
  // because `Content-Length` counts bytes, not characters, and a message may not be ASCII.
  def frame(body: Text): Data =
    import codepages.utf8Codepage
    val payload: Data = body.in[Data]

    t"Content-Length: ${payload.length}\r\n\r\n$body".in[Data]

  // Reads framed messages from a channel until it is exhausted, handing each to `receive`. The
  // observer sees the message as it arrived — before parsing, so a malformed message is observed
  // too, and without the framing, so both directions read alike in a log.
  // A malformed frame is reported through the tactic the reader task supplies.
  def pump(consume source: (Stream[Data] over Credit)^, observer: Lsp.Observer^)
    ( receive: Text => Unit )
    ( using Tactic[Framing.Error] )
  :   Unit =

    pumpWhile(source, observer): message =>
      receive(message)
      true

  // As `pump`, until `receive` says, of a message, that there is to be no other: the next is
  // then not waited for, so a server which has been told to exit does not read on from a
  // channel which may never be closed.
  def pumpWhile(consume source: (Stream[Data] over Credit)^, observer: Lsp.Observer^)
    ( receive: Text => Boolean )
    ( using Tactic[Framing.Error] )
  :   Unit =

    val exhausted: Boolean = source.chunks.frames[ContentLength].all: frame =>
      val message: Text = frame.utf8
      observer.received(message)
      receive(message)
