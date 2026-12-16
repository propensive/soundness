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

import charsets.utf8Charset
import codepages.utf8Codepage
import dynamicAccess.dynamicJson
import errorDiagnostics.stackTracesDiagnostics
import internetAccess.online
import logging.silentLogging
import strategies.throwUnsafely
import textSanitizers.skipSanitizer

object FakeModel:
  // One request as the provider saw it. The body is `Unset` for a request that had none.
  case class Exchange
    ( method: Http.Method, path: Text, headers: List[Http.Header], body: Optional[Text] )

  def reply(json: Text): Http.Response = Http.Response(Http.Ok)(json)

  def failure(status: Http.Status, kind: Text, message: Text): Http.Response =
    Http.Response(status):
      t"""{"type": "error", "error": {"type": "$kind", "message": "$message"}}"""

  // A minimal successful Messages reply.
  def answer(text: Text): Http.Response = reply:
    t"""{"id": "msg_1", "model": "claude-sonnet-4-5", "role": "assistant",
         "content": [{"type": "text", "text": "$text"}],
         "stop_reason": "end_turn",
         "usage": {"input_tokens": 7, "output_tokens": 13}}"""

  // A Message Batches object, as returned on creation and retrieval.
  def batch(status: Text, processing: Int, succeeded: Int, errored: Int): Text =
    t"""{"id": "msgbatch_1", "type": "message_batch", "processing_status": "$status",
         "request_counts": {"processing": $processing, "succeeded": $succeeded,
                            "errored": $errored, "canceled": 0, "expired": 0}}"""

  // A batch's results file: one succeeded structured reply and one errored request.
  val results: Text = scala.List
    ( t"""{"custom_id": "first", "result": {"type": "succeeded", "message": {"id": "msg_9", "model": "claude-sonnet-4-5", "role": "assistant", "content": [{"type": "text", "text": "{\\"ticker\\": \\"AAPL\\", \\"rating\\": \\"buy\\"}"}], "stop_reason": "end_turn", "usage": {"input_tokens": 3, "output_tokens": 9}}}}""",
      t"""""",
      t"""{"custom_id": "second", "result": {"type": "errored", "error": {"type": "error", "error": {"type": "invalid_request_error", "message": "too long"}}}}""" )
  . mkString("\n").tt

  // A complete streamed turn: the full Messages event sequence, including a `ping`, split
  // text deltas, and the usage convention (input on `message_start`, output on
  // `message_delta`).
  val streamed: Text = scala.List
    ( t"""event: message_start""",
      t"""data: {"type": "message_start", "message": {"id": "msg_2", "model": "claude-sonnet-4-5", "usage": {"input_tokens": 11, "output_tokens": 1}}}""",
      t"""""",
      t"""event: content_block_start""",
      t"""data: {"type": "content_block_start", "index": 0, "content_block": {"type": "text", "text": ""}}""",
      t"""""",
      t"""event: ping""",
      t"""data: {"type": "ping"}""",
      t"""""",
      t"""event: content_block_delta""",
      t"""data: {"type": "content_block_delta", "index": 0, "delta": {"type": "text_delta", "text": "fjord of "}}""",
      t"""""",
      t"""event: content_block_delta""",
      t"""data: {"type": "content_block_delta", "index": 0, "delta": {"type": "text_delta", "text": "Norway"}}""",
      t"""""",
      t"""event: content_block_stop""",
      t"""data: {"type": "content_block_stop", "index": 0}""",
      t"""""",
      t"""event: message_delta""",
      t"""data: {"type": "message_delta", "delta": {"stop_reason": "end_turn"}, "usage": {"output_tokens": 9}}""",
      t"""""",
      t"""event: message_stop""",
      t"""data: {"type": "message_stop"}""",
      t"""""" )
  . mkString("\n").tt

  // A streamed tool call whose arguments arrive as split partial JSON.
  val streamedTool: Text = scala.List
    ( t"""event: message_start""",
      t"""data: {"type": "message_start", "message": {"id": "msg_3", "model": "claude-sonnet-4-5", "usage": {"input_tokens": 5, "output_tokens": 1}}}""",
      t"""""",
      t"""event: content_block_start""",
      t"""data: {"type": "content_block_start", "index": 0, "content_block": {"type": "tool_use", "id": "toolu_1", "name": "price", "input": {}}}""",
      t"""""",
      t"""event: content_block_delta""",
      t"""data: {"type": "content_block_delta", "index": 0, "delta": {"type": "input_json_delta", "partial_json": "{\\"tick"}}""",
      t"""""",
      t"""event: content_block_delta""",
      t"""data: {"type": "content_block_delta", "index": 0, "delta": {"type": "input_json_delta", "partial_json": "er\\": \\"AAPL\\"}"}}""",
      t"""""",
      t"""event: content_block_stop""",
      t"""data: {"type": "content_block_stop", "index": 0}""",
      t"""""",
      t"""event: message_delta""",
      t"""data: {"type": "message_delta", "delta": {"stop_reason": "tool_use"}, "usage": {"output_tokens": 4}}""",
      t"""""",
      t"""event: message_stop""",
      t"""data: {"type": "message_stop"}""",
      t"""""" )
  . mkString("\n").tt

// A fake Messages API: routes on method and path, records the conversation — headers and
// bodies — and replies with canned envelopes, so the whole wire layer is exercised with no
// network. A *pure* function, so that `FakeModel` is itself pure: `Http.Backend` is required
// unadorned by everything that summons one.
class FakeModel(route: (Http.Method, Text, Int) -> Http.Response) extends Http.Backend:
  // [test-harness] fake model records exchanges in test
  @scala.caps.unsafe.untrackedCaptures
  var exchanges: List[FakeModel.Exchange] = Nil

  def request
    ( url: Text, method: Http.Method, headers: List[Http.Header], body: Stream.Source[Data]^ )
    ( using Tactic[Connect.Error] )
  :   Http.Response =

    val data = body().memoize
    val sent = if data.nil then Unset else data.read[Text]
    val path = url.skip(t"http://model.test".length)
    val attempt = exchanges.size
    exchanges ::= FakeModel.Exchange(method, path, headers, sent)

    route(method, path, attempt)

// A structured answer type for these tests; `Verdict` is a probably name in the umbrella.
case class Appraisal(ticker: Text, rating: Text) derives Discernible

object AnthropicTests extends Suite("anthropic", m"Anthropic dialect tests"):
  import Llm.{Content, Role, Stop, Usage}

  val target: Anthropic = Anthropic(t"claude-sonnet-4-5", t"sk-test").on(url"http://model.test")

  def sent(fake: FakeModel): Json =
    fake.exchanges.reverse.head.let(_.body).or(panic(m"the fake recorded a body")).read[Json]

  def header(fake: FakeModel, name: Text): Optional[Text] =
    fake.exchanges.reverse.head.let(_.headers.filter(_.key == name).head).let(_.value)

  def run(): Unit =
    test(m"a one-shot ask decodes the reply"):
      given fake: FakeModel = FakeModel((_, _, _) => FakeModel.answer(t"Suur Munamägi"))
      val reply = target.session(llm.ask(t"Tallest mountain in Estonia?"))
      (reply.text, reply.stop, reply.usage, reply.id.let(_.text))
    . assert(_ == (t"Suur Munamägi", Stop.Ended, Usage(7, 13), t"msg_1"))

    test(m"the request carries the model, system and message"):
      given fake: FakeModel = FakeModel((_, _, _) => FakeModel.answer(t"yes"))
      target.prompted(t"Be terse.").limit(512).session(llm.ask(t"Ready?"))
      val json = sent(fake)

      ( json.model.as[Text], json.system.as[Text], json.max_tokens.as[Int],
        json.messages(0).role.as[Text], json.messages(0).content(0).text.as[Text] )
    . assert(_ == (t"claude-sonnet-4-5", t"Be terse.", 512, t"user", t"Ready?"))

    test(m"unset knobs are omitted from the request"):
      given fake: FakeModel = FakeModel((_, _, _) => FakeModel.answer(t"yes"))
      target.session(llm.ask(t"Ready?"))
      val body = fake.exchanges.reverse.head.let(_.body).or(panic(m"the fake recorded a body"))

      ( body.contains(t"temperature"), body.contains(t"stop_sequences"),
        body.contains(t"tools") )
    . assert(_ == (false, false, false))

    test(m"the wire headers are sent"):
      given fake: FakeModel = FakeModel((_, _, _) => FakeModel.answer(t"yes"))
      target.session(llm.ask(t"Ready?"))
      (header(fake, t"x-api-key"), header(fake, t"anthropic-version"))
    . assert(_ == (t"sk-test", t"2023-06-01"))

    test(m"the endpoint is the Messages API"):
      given fake: FakeModel = FakeModel((_, _, _) => FakeModel.answer(t"yes"))
      target.session(llm.ask(t"Ready?"))
      val exchange = fake.exchanges.reverse.head.or(panic(m"the fake recorded an exchange"))
      (exchange.method, exchange.path)
    . assert(_ == (Http.Post, t"/v1/messages"))

    test(m"a structured answer sends the schema as the reply's format"):
      given fake: FakeModel = FakeModel: (_, _, _) =>
        FakeModel.answer(t"""{\\"ticker\\": \\"AAPL\\", \\"rating\\": \\"buy\\"}""")

      val verdict = target.session(llm.solicit[Appraisal](t"Summarise."))
      val json = sent(fake)
      val body = fake.exchanges.reverse.head.let(_.body).or(panic(m"the fake recorded a body"))

      ( verdict,
        json.output_config.format.`type`.as[Text],
        json.output_config.format.schema.properties.ticker.`type`.as[Text],
        json.output_config.format.schema.required.as[List[Text]],
        body.contains(t"tools"), body.contains(t"optional") )
    . assert(_ == ( Appraisal(t"AAPL", t"buy"), t"json_schema", t"string",
                    List(t"ticker", t"rating"), false, false ))

    test(m"a structured reply that is not JSON raises Malformed"):
      given fake: FakeModel = FakeModel((_, _, _) => FakeModel.answer(t"not json"))
      capture[Llm.Error](target.session(llm.solicit[Appraisal](t"Summarise."))).reason
    . assert(_ == Llm.Error.Reason.Malformed)

    test(m"caching marks the system prompt as a cache breakpoint"):
      given fake: FakeModel = FakeModel((_, _, _) => FakeModel.answer(t"yes"))
      target.prompted(t"Be terse.").caching.session(llm.ask(t"Ready?"))
      val json = sent(fake)
      (json.system(0).text.as[Text], json.system(0).cache_control.`type`.as[Text])
    . assert(_ == (t"Be terse.", t"ephemeral"))

    test(m"a batch is submitted, awaited and its outcomes decoded"):
      given fake: FakeModel = FakeModel: (method, path, _) =>
        (method, path) match
          case (Http.Post, t"/v1/messages/batches") =>
            FakeModel.reply(FakeModel.batch(t"in_progress", 2, 0, 0))

          case (Http.Get, t"/v1/messages/batches/msgbatch_1") =>
            FakeModel.reply(FakeModel.batch(t"ended", 0, 1, 1))

          case (Http.Get, t"/v1/messages/batches/msgbatch_1/results") =>
            FakeModel.reply(FakeModel.results)

          case _ =>
            FakeModel.failure(Http.NotFound, t"not_found_error", t"no such resource")

      val requests =
        List
          ( Llm.Request(Llm.Id.request(t"first"), t"Summarise AAPL."),
            Llm.Request(Llm.Id.request(t"second"), t"Summarise MSFT.") )

      val submitted = target.prompted(t"Be terse.").elicitAll[Appraisal](requests)
      val json = fake.exchanges.reverse.head.let(_.body).or(panic(m"the fake recorded a body")).read[Json]
      val ended = submitted.await(0)

      val outcomes = ended.outcomes().map: outcome =>
        outcome.result match
          case error: Llm.Error => (outcome.id.text, Universal.toString(error.reason).tt)
          case verdict: Appraisal => (outcome.id.text, verdict.rating)

      ( json.requests(0).custom_id.as[Text],
        json.requests(0).params.output_config.format.`type`.as[Text],
        json.requests(0).params.system.as[Text],
        submitted.id.text, submitted.status, ended.status, ended.counts.succeeded,
        outcomes )
    . assert(_ == ( t"first", t"json_schema", t"Be terse.", t"msgbatch_1",
                    Anthropic.Batch.Status.Processing, Anthropic.Batch.Status.Ended, 1,
                    List((t"first", t"buy"), (t"second", t"Invalid")) ))

    test(m"a batch is resumed from its identifier"):
      given fake: FakeModel = FakeModel: (_, _, _) =>
        FakeModel.reply(FakeModel.batch(t"ended", 0, 2, 0))

      val id: Llm.Id[Anthropic.Batch[?]] = t"msgbatch_1".as[Llm.Id[Anthropic.Batch[?]]]
      val batch = target.batch[Appraisal](id)
      (batch.status, batch.counts.succeeded)
    . assert(_ == (Anthropic.Batch.Status.Ended, 2))

    test(m"a request identifier with a space is rejected before submission"):
      capture[Llm.Error](Llm.Id.request(t"no spaces")).reason
    . assert(_ == Llm.Error.Reason.Invalid)

    test(m"a rate limit with retry-after is retried"):
      given fake: FakeModel = FakeModel: (_, _, attempt) =>
        if attempt == 0
        then Http.Response(Http.TooManyRequests, retryAfter = t"0"):
          t"""{"type": "error", "error": {"type": "rate_limit_error", "message": "slow down"}}"""
        else FakeModel.answer(t"eventually")

      val reply = target.session(llm.ask(t"Ready?"))
      (reply.text, fake.exchanges.size)
    . assert(_ == (t"eventually", 2))

    test(m"an authentication failure raises Unauthorized with the status"):
      given fake: FakeModel = FakeModel: (_, _, _) =>
        FakeModel.failure(Http.Unauthorized, t"authentication_error", t"invalid x-api-key")

      val error = capture[Llm.Error](target.session(llm.ask(t"Ready?")))
      (error.reason, error.status)
    . assert(_ == (Llm.Error.Reason.Unauthorized, 401))

    test(m"an unrecognized error code is preserved under Provider"):
      given fake: FakeModel = FakeModel: (_, _, _) =>
        FakeModel.failure(Http.InternalServerError, t"novel_error", t"strange")

      capture[Llm.Error](target.session(llm.ask(t"Ready?"))).reason
    . assert(_ == Llm.Error.Reason.Provider(t"novel_error"))

    test(m"a streamed turn assembles text, usage and identity"):
      given fake: FakeModel = FakeModel((_, _, _) => FakeModel.reply(FakeModel.streamed))

      val reply = target.session(llm.stream(t"go").reply())
      (reply.text, reply.usage, reply.id.let(_.text), reply.stop)
    . assert(_ == (t"fjord of Norway", Usage(11, 9), t"msg_2", Stop.Ended))

    test(m"streamed deltas arrive incrementally"):
      given fake: FakeModel = FakeModel((_, _, _) => FakeModel.reply(FakeModel.streamed))

      target.session(llm.stream(t"go").text.to[List])
    . assert(_ == List(t"fjord of ", t"Norway"))

    test(m"a streamed request asks for a stream"):
      given fake: FakeModel = FakeModel((_, _, _) => FakeModel.reply(FakeModel.streamed))

      target.session(llm.stream(t"go").reply())
      sent(fake).stream.as[Boolean]
    . assert(_ == true)

    test(m"streamed tool arguments assemble across deltas"):
      given fake: FakeModel = FakeModel((_, _, _) => FakeModel.reply(FakeModel.streamedTool))

      val reply = target.session(llm.stream(t"go").reply())
      (reply.stop, reply.toolCalls)
    . assert:
        _ == (Stop.ToolCall, List(Content.ToolUse(t"toolu_1", t"price", j"""{"ticker": "AAPL"}""")))

    test(m"a tool result round-trips to the wire shape"):
      given fake: FakeModel = FakeModel((_, _, _) => FakeModel.answer(t"noted"))

      target.session:
        llm.ask
          ( Llm.Message
              ( Role.User,
                List(Content.ToolResult(t"toolu_1", List(Content.Textual(t"42.5")))) ) )

      val block = sent(fake).messages(0).content(0)
      (block.`type`.as[Text], block.tool_use_id.as[Text], block.content(0).text.as[Text])
    . assert(_ == (t"tool_result", t"toolu_1", t"42.5"))

    test(m"countTokens reads the count"):
      given fake: FakeModel = FakeModel: (_, path, _) =>
        if path == t"/v1/messages/count_tokens" then FakeModel.reply(t"""{"input_tokens": 42}""")
        else FakeModel.answer(t"no")

      target.countTokens(List(Llm.Message(Role.User, t"hello")))
    . assert(_ == 42)
