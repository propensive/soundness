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
import proscenium.dysasymptotics.linearSize // the suites read list sizes; the cost is irrelevant here

import scala.collection.mutable as scm

import errorDiagnostics.stackTracesDiagnostics
import strategies.throwUnsafely

object Scripted:
  def reply(text: Text, usage: Llm.Usage = Llm.Usage(3, 5)): Llm.Reply =
    Llm.Reply(Llm.Message(Llm.Role.Assistant, text), Llm.Stop.Ended, usage)

// A scripted dialect: answers each exchange from a queue and records what it was asked, so the
// session's history handling, commit atomicity and accumulation are exercised with no provider,
// no HTTP and no socket.
class Scripted
  ( answers: List[Llm.Reply] = List(), scripts: List[List[Llm.Event]] = List() )
extends Llm.Dialect:
  val calls: scm.ListBuffer[Llm.Exchange] = scm.ListBuffer()
  private val replies: scm.Queue[Llm.Reply] = scm.Queue(answers.stdlib*)
  private val streams: scm.Queue[List[Llm.Event]] = scm.Queue(scripts.stdlib*)

  def name: Text = "scripted"

  def exchange(turn: Llm.Exchange): Llm.Reply =
    calls.append(turn)
    replies.dequeue()

  def stream(turn: Llm.Exchange): Iterator[Llm.Event]^{this, scala.caps.any} =
    calls.append(turn)
    streams.dequeue().iterator

object Tests extends Suite("llm", m"Sibylline tests"):
  import Llm.{Content, Event, Message, Role, Settings, Stop, Usage}
  import Event.Increment

  def session(consume dialect: Llm.Dialect^, system: Optional[Text] = Unset): Llm.Session^ =
    Llm.Session(dialect, system, List(), Settings(), List())

  def run(): Unit =
    suite(m"Conversation tests"):
      test(m"a one-shot ask returns the scripted reply"):
        val dialect = Scripted(List(Scripted.reply("Suur Munamägi")))
        session(dialect).ask("Tallest mountain in Estonia?").text
      . assert(_ == "Suur Munamägi")

      test(m"asking commits both turns to history"):
        val dialect = Scripted(List(Scripted.reply("Suur Munamägi")))
        val handle = session(dialect)
        handle.ask("Tallest mountain in Estonia?")
        handle.history.size
      . assert(_ == 2)

      test(m"a second ask sends the accumulated history"):
        val dialect = Scripted(List(Scripted.reply("one"), Scripted.reply("two")))
        val handle = session(dialect)
        handle.ask("first")
        handle.ask("second")
        dialect.calls.last.history.size
      . assert(_ == 3)

      test(m"usage folds across turns"):
        val dialect =
          Scripted(List(Scripted.reply("one", Usage(3, 5)), Scripted.reply("two", Usage(7, 11))))

        val handle = session(dialect)
        handle.ask("first")
        handle.ask("second")
        handle.usage
      . assert(_ == Usage(10, 16))

      test(m"recorded messages are sent but cost nothing"):
        val dialect = Scripted(List(Scripted.reply("seen")))
        val handle = session(dialect)
        handle.record(Message(Role.User, "context"))
        handle.record(Message(Role.Assistant, "noted"))
        handle.ask("question")
        (dialect.calls.last.history.size, handle.usage.input)
      . assert(_ == (3, 3))

      test(m"the system prompt reaches the dialect out-of-band"):
        val dialect = Scripted(List(Scripted.reply("yes")))
        val handle = session(dialect, system = "Be terse.")
        handle.ask("Ready?")
        dialect.calls.last.system
      . assert(_ == "Be terse.")

    suite(m"Vocabulary tests"):
      test(m"absent optional counts stay absent when folded"):
        Usage(1, 2) + Usage(3, 4)
      . assert(_ == Usage(4, 6))

      test(m"present optional counts fold into totals"):
        Usage(1, 2, cacheRead = 10) + Usage(3, 4, cacheRead = 5, reasoning = 7)
      . assert(_ == Usage(4, 6, cacheRead = 15, reasoning = 7))

      test(m"a reply's text concatenates only its textual blocks"):
        Scripted.reply("one").copy
          ( message = Message
              ( Role.Assistant,
                List
                  ( Content.Textual("one "),
                    Content.Thinking("hmm"),
                    Content.Textual("two") ) ) )
        . text
      . assert(_ == "one two")

      test(m"a reply's tool calls are just its tool-use blocks"):
        val call = Content.ToolUse("id1", "price", j"""{"ticker": "AAPL"}""")

        Scripted.reply("x").copy
          ( message = Message(Role.Assistant, List(Content.Textual("…"), call)) )
        . toolCalls
      . assert(_ == List(Content.ToolUse("id1", "price", j"""{"ticker": "AAPL"}""")))

    suite(m"Streaming tests"):
      def script(chunks: Text*): List[Event] =
        val head = List(Event.Started(Llm.Id("msg_1"), "scripted-1"), Event.Opened(0, Content.Textual("")))
        val tail = List(Event.Closed(0), Event.Update(Stop.Ended, Usage(2, 9)), Event.Finished)
        head + chunks.map { chunk => Event.Delta(0, Increment.Textual(chunk)) } + tail

      test(m"text deltas stream in order"):
        val dialect = Scripted(scripts = List(script("fjord", " of ", "Norway")))
        val handle = session(dialect)
        val response = handle.stream("go")
        response.text.to[List]
      . assert(_ == List("fjord", " of ", "Norway"))

      test(m"draining a response assembles the full reply"):
        val dialect = Scripted(scripts = List(script("fjord", " of ", "Norway")))
        val handle = session(dialect)
        handle.stream("go").reply().text
      . assert(_ == "fjord of Norway")

      test(m"a partially-consumed stream still completes on reply"):
        val dialect = Scripted(scripts = List(script("fjord", " of ", "Norway")))
        val handle = session(dialect)
        val response = handle.stream("go")
        response.text.next()
        response.reply().text
      . assert(_ == "fjord of Norway")

      test(m"reply is idempotent"):
        val dialect = Scripted(scripts = List(script("fjord")))
        val handle = session(dialect)
        val response = handle.stream("go")
        (response.reply(), response.reply())
      . assert { case (first, second) => first == second }

      test(m"draining commits both turns and the usage"):
        val dialect = Scripted(scripts = List(script("fjord")))
        val handle = session(dialect)
        handle.stream("go").reply()
        (handle.history.size, handle.usage)
      . assert(_ == (2, Usage(2, 9)))

      test(m"an abandoned stream commits nothing"):
        val dialect = Scripted(scripts = List(script("fjord")))
        val handle = session(dialect)
        handle.stream("go")
        handle.history.size
      . assert(_ == 0)

      test(m"the streamed reply carries its id and model"):
        val dialect = Scripted(scripts = List(script("fjord")))
        val handle = session(dialect)
        val reply = handle.stream("go").reply()
        (reply.id.let(_.text), reply.model)
      . assert(_ == ("msg_1", "scripted-1"))

      test(m"streamed tool arguments parse when the block closes"):
        val events: List[Event] =
          List
            ( Event.Started(Unset, Unset),
              Event.Opened(0, Content.ToolUse("id1", "price", j"{}")),
              Event.Delta(0, Increment.Arguments("""{"tick""")),
              Event.Delta(0, Increment.Arguments("""er": "AAPL"}""")),
              Event.Closed(0),
              Event.Update(Stop.ToolCall, Unset),
              Event.Finished )

        val dialect = Scripted(scripts = List(events))
        val handle = session(dialect)
        val reply = handle.stream("go").reply()
        (reply.stop, reply.toolCalls)
      . assert(_ == (Stop.ToolCall, List(Content.ToolUse("id1", "price", j"""{"ticker": "AAPL"}"""))))

      test(m"a stream that ends early raises Interrupted"):
        val events: List[Event] =
          List
            ( Event.Started(Unset, Unset),
              Event.Opened(0, Content.Textual("")),
              Event.Delta(0, Increment.Textual("fjo")) )

        val dialect = Scripted(scripts = List(events))
        val handle = session(dialect)
        capture[Llm.Error](handle.stream("go").reply()).reason
      . assert(_ == Llm.Error.Reason.Interrupted)

      test(m"an unclosed block raises Interrupted even when finished"):
        val events: List[Event] =
          List
            ( Event.Started(Unset, Unset),
              Event.Opened(0, Content.Textual("")),
              Event.Delta(0, Increment.Textual("fjo")),
              Event.Finished )

        val dialect = Scripted(scripts = List(events))
        val handle = session(dialect)
        capture[Llm.Error](handle.stream("go").reply()).reason
      . assert(_ == Llm.Error.Reason.Interrupted)

