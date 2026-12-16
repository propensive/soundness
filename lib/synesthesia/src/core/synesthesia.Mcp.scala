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
package synesthesia

import scala.annotation.*

import anticipation.*
import beneficence.*
import contingency.*
import distillate.*
import fulminate.*
import gossamer.*
import hieroglyph.*
import inimitable.*
import jacinta.*
import obligatory.*
import parasite.*
import prepositional.*
import revolution.*
import rudiments.*
import scintillate.*
import spectacular.*
import telekinesis.*
import turbulence.*
import urticose.*
import vacuous.*
import wisteria.*
import zephyrine.*

object Mcp:
  val version = t"2025-11-25"

  type Cursor = Text

  // The content-block vocabulary (`ContentBlock` and its members, resource contents, `Icon`,
  // `Annotations`, `Role`) lives in the `content` component's `object Content`, shared with the
  // Agent Client Protocol; the export preserves the `Mcp.TextContent` spelling for MCP code.
  export Content.*

  // Anchor givens for the MCP records derived in many places: those shared across protocol types
  // and the variants the hand-written sum codecs dispatch to via `.json`/`.as`. Deriving each
  // once here lets every consumer reference it instead of re-inline-expanding the whole
  // derivation — together with the content-block anchors (which moved to `object Content` with
  // their types) they cut a clean `synesthesia.core` compile by ~25%. Only genuinely
  // multiply-shared records are anchored: anchoring rarely-shared types regresses, since each
  // anchor still costs one derivation and enlarges the implicit-search space everywhere.
  object Implementation:
    given (Tactic[Json.Error]) => Implementation is Json.Decodable =
      Json.DecodableDerivation.derived

    given Implementation is Json.Encodable = Json.EncodableDerivation.derived

  object BaseMetadata:
    given (Tactic[Json.Error]) => BaseMetadata is Json.Decodable =
      Json.DecodableDerivation.derived

    given BaseMetadata is Json.Encodable = Json.EncodableDerivation.derived

  def send[interface <: Mcp.Server](id: Text, server: interface, mcpInterface: Interface)
    ( dispatch: Json => Optional[Json] )
    ( using request: Http.Request )
    ( using Monitor, Probate, Online )
  :   Http.Response =

    import formatting.compactJsonFormatting
    import codepages.utf8Codepage

    given mcpSessionId: ("mcpSessionId" is Directive of Text) = identity(_)
    given mcpProtocolVersion: ("mcpProtocolVersion" is Directive of Text) = identity(_)
    given lastEventId: ("lastEventId" is Directive of Text) = identity(_)

    recover:
      case error: Parse.Error =>
        Http.Response(Http.Ok):
          JsonRpc.failure(-32700, t"Parse error: ${error.message}".show)

        . mcpSessionId = id

      case error: Truncation.Error =>
        Http.Response(Http.Ok):
          JsonRpc.failure(-32700, t"Parse error: ${error.message}".show)

        . mcpSessionId = id

      case error: Json.Error =>
        Http.Response(Http.Ok):
          JsonRpc.failure(-32600, t"Invalid request: ${error.message}".show)

        . mcpSessionId = id

    . protect:
        try
          request.method match
            case Http.Options =>
              Http.Response
                ( Http.NoContent,
                  mcpProtocolVersion = version,
                  mcpSessionId       = id )
                (  )

            case Http.Get =>
              Http.Response
                ( Http.Ok,
                  connection         = t"keep-alive",
                  cacheControl       = t"no-cache",
                  mcpProtocolVersion = version,
                  mcpSessionId       = id )
                ( mcpInterface.stream )

            case Http.Post =>
              val input = request.body().memoize.read[Json]

              // A failure answers under the request's id, so that the client can match it.
              val requestId: Optional[Json] = safely(input.as[Correlation]).let(_.id)

              def failure(code: Int, message: Text): Http.Response =
                Http.Response
                  ( Http.Ok,
                    mcpProtocolVersion = version,
                    mcpSessionId       = id )
                  ( JsonRpc.failure(code, message, requestId) )

              try
                dispatch(input).let: json =>
                  import formatting.indentedJsonFormatting

                  Http.Response
                    ( Http.Ok,
                      mcpProtocolVersion = version,
                      mcpSessionId       = id )
                    ( json )

                . or:
                    Http.Response
                      ( Http.Accepted,
                        mcpProtocolVersion = version,
                        mcpSessionId       = id )
                      (  )
              catch
                case error: Mcp.Error     => failure(InvalidParams, error.message.text)
                case error: JsonRpc.Error => failure(MethodNotFound, error.message.text)

                case Survivable(error) =>
                  failure(InternalError, t"Internal error: ${error.gist}")

            case _ =>
              Http.Response
                ( Http.MethodNotAllowed,
                  mcpProtocolVersion = version,
                  mcpSessionId       = id )
                (  )
        catch
          case Survivable(error) =>
            Http.Response(Http.Ok, mcpSessionId = id):
              JsonRpc.failure(InternalError, t"Internal error: ${error.gist}")

  // The correlation id of a request, read on its own so that a failure can echo it whatever
  // else the request lacks.
  private case class Correlation(id: Optional[Json] = Unset) derives Discernible

  case class TaskAugmented(task: Optional[TaskMetadata] = Unset)

  object TextInt:
    given encodable: TextInt is Json.Encodable = Json.Encodable({ () => Morphology.Any }):
      _.id.absolve match
        case text: Text => text.in[Json]
        case int: Int   => int.in[Json]

    given decodable: Tactic[Json.Error] => TextInt is Json.Decodable =
      Json.Decodable(Morphology.Any): json => TextInt(safely(json.as[Int]).or(json.as[Text]))

    // Every other type in `Mcp` is a case class or an enum, and derives its inspection
    // structurally. `TextInt` cannot: its `id` is a `Text | Int` union, for which no instance
    // exists, so the derivation would render the field with its `toString`. Matching the union
    // here keeps the product form and shows which side of it the identifier came from.
    given inspectable: [textInt <: TextInt] => textInt is Inspectable = textInt =>
      val value: Text | Int = (textInt: TextInt).id

      val id = value.absolve match
        case text: Text => text.inspect
        case int: Int   => int.inspect

      t"TextInt(id:$id)"

  case class TextInt(id: Text | Int)

  val ParseError = -32700
  val InvalidRequest = -32600
  val MethodNotFound = -32601
  val InvalidParams = -32602
  val InternalError = -32603
  val UrlElicitationRequired = -32042

  case class TaskMetadata(ttl: Optional[Int] = Unset)
  case class RelatedTaskMetadata(taskId: Text)

  case class BaseMetadata(name: Text, title: Optional[Text] = Unset)

  case class Implementation
    ( name:        Text,
      title:       Optional[Text]       = Unset,
      icons:       Optional[List[Icon]] = Unset,
      version:     Text,
      description: Optional[Text]       = Unset,
      websiteUrl:  Optional[Text]       = Unset )

  case class ClientInfo
    ( name:        Text,
      title:       Text,
      version:     Text,
      description: Text,
      icons:       Optional[List[Icon]] = Unset )

  case class ServerInfo
    ( name:        Text,
      title:       Text,
      version:     Text,
      description: Text,
      icons:       Optional[List[Icon]] = Unset,
      websiteUrl:  HttpUrl )

  case class Initialize
    ( protocolVersion: Text,
      capabilities:    ServerCapabilities,
      serverInfo:      Implementation,
      instructions:    Optional[Text]     = Unset )

  case class ListChanged(listChanged: Optional[Boolean] = Unset)
  case class Resources(subscribe: Optional[Boolean] = true, listChanged: Optional[Boolean] = true)
  case class Sampling(context: Optional[Json] = Unset, tools: Optional[Json] = Unset)
  derives Discernible
  case class Elicitation(form: Optional[Json] = Unset, url: Optional[Json] = Unset)
  derives Discernible
  case class RequestsElicitation(create: Optional[Json] = Unset) derives Discernible
  case class Call(call: Optional[Json] = Unset) derives Discernible
  case class RequestsSampling(createMessage: Optional[Json] = Unset) derives Discernible

  case class Tasks
    ( list:     Optional[Json]     = Unset,
      cancel:   Optional[Json]     = Unset,
      requests: Optional[Requests] = Unset )

  case class ListTasks(nextCursor: Optional[Cursor] = Unset, tasks: List[Task] = Nil)

  case class Requests
    ( sampling:    Optional[RequestsSampling]    = Unset,
      elicitation: Optional[RequestsElicitation] = Unset,
      tools:       Optional[Call]                = Unset )

  case class ServerCapabilities
    ( experimental: Optional[Map[Text, Json]] = Unset,
      logging:      Optional[Json]            = Unset,
      completions:  Optional[Json]            = Unset,
      prompts:      Optional[ListChanged]     = ListChanged(true),
      resources:    Optional[Resources]       = Resources(),
      tools:        ListChanged               = ListChanged(true),
      tasks:        Optional[Tasks]           = Unset )

  case class ClientCapabilities
    ( experimental: Optional[Map[Text, Json]] = Unset,
      roots:        Optional[ListChanged]     = Unset,
      sampling:     Optional[Sampling]        = Unset,
      elicitation:  Optional[Elicitation]     = Unset,
      tasks:        Optional[Tasks]           = Unset )

  case class Context(arguments: Optional[Map[Text, Text]] = Unset)
  case class ListResources(nextCursor: Optional[Cursor] = Unset, resources: List[Resource] = Nil)

  case class ListResourceTemplates
    ( nextCursor: Optional[Cursor] = Unset, resourceTemplates: List[ResourceTemplate] = Nil )

  case class ReadResource(contents: List[Contents] = Nil)

  case class Resource
    ( name:        Text,
      uri:         Text,
      title:       Optional[Text]       = Unset,
      description: Optional[Text]       = Unset,
      icons:       Optional[List[Icon]] = Unset,
      mimeType:    Optional[Text]       = Unset,
      annotations: Annotations          = Annotations(),
      size:        Optional[Long]       = Unset,
      _meta:       Optional[Json]       = Unset )

  case class ResourceTemplate
    ( name:        Text,
      title:       Optional[Text]       = Unset,
      icons:       Optional[List[Icon]] = Unset,
      uriTemplate: Text,
      description: Optional[Text]       = Unset,
      mimeType:    Optional[Text]       = Unset,
      annotations: Annotations          = Annotations(),
      _meta:       Optional[Json]       = Unset )

  case class ListPrompts(nextCursor: Optional[Cursor] = Unset, prompts: List[Prompt] = Nil)

  case class Complete(completion: Completion)

  case class Completion
    ( values: List[Text] = Nil, total: Optional[Int] = Unset, hasMore: Optional[Boolean] = Unset )

  object TaskSupport:
    given encodable: TaskSupport is Json.Encodable = Json.Encodable({ () => Morphology.Str }):
      case TaskSupport.Forbidden => t"forbidden".in[Json]
      case TaskSupport.Optional  => t"optional".in[Json]
      case TaskSupport.Required  => t"required".in[Json]

    given decodable: Tactic[Json.Error] => TaskSupport is Json.Decodable =
      Json.Decodable(Morphology.Str): json =>
        json.as[Text] match
          case t"forbidden" => TaskSupport.Forbidden
          case t"optional"  => TaskSupport.Optional
          case t"required"  => TaskSupport.Required
          case _            => abort(Json.Error(Json.Error.Reason.OutOfRange))

  enum TaskSupport:
    case Forbidden, Optional, Required

  object LoggingLevel:
    given encodable: LoggingLevel is Json.Encodable =
      Json.Encodable{ () => Morphology.Str }(_.identifier.lower.in[Json])

    given decodable: Tactic[Json.Error] => LoggingLevel is Json.Decodable =
      Json.Decodable(Morphology.Str): json =>
        json.as[Text] match
          case t"debug"     => LoggingLevel.Debug
          case t"info"      => LoggingLevel.Info
          case t"notice"    => LoggingLevel.Notice
          case t"warning"   => LoggingLevel.Warning
          case t"error"     => LoggingLevel.Error
          case t"critical"  => LoggingLevel.Critical
          case t"alert"     => LoggingLevel.Alert
          case t"emergency" => LoggingLevel.Emergency
          case _            => abort(Json.Error(Json.Error.Reason.OutOfRange))

  enum LoggingLevel derives Discernible:
    case Debug, Info, Notice, Warning, Error, Critical, Alert, Emergency

  case class LoggingMessage(level: LoggingLevel, logger: Optional[Text] = Unset, data: Json)
  derives Discernible

  object TaskStatus:
    given encodable: TaskStatus is Json.Encodable = Json.Encodable({ () => Morphology.Str }):
      case TaskStatus.Working       => t"working".in[Json]
      case TaskStatus.InputRequired => t"input_required".in[Json]
      case TaskStatus.Completed     => t"completed".in[Json]
      case TaskStatus.Failed        => t"failed".in[Json]
      case TaskStatus.Cancelled     => t"cancelled".in[Json]

    given decodable: Tactic[Json.Error] => TaskStatus is Json.Decodable =
      Json.Decodable(Morphology.Str): json =>
        json.as[Text] match
          case t"working"        => TaskStatus.Working
          case t"input_required" => TaskStatus.InputRequired
          case t"completed"      => TaskStatus.Completed
          case t"failed"         => TaskStatus.Failed
          case t"cancelled"      => TaskStatus.Cancelled
          case _                 => abort(Json.Error(Json.Error.Reason.OutOfRange))

  enum TaskStatus:
    case Working, InputRequired, Completed, Failed, Cancelled

  case class PromptArgument
    ( name:        Text,
      title:       Optional[Text]    = Unset,
      description: Optional[Text]    = Unset,
      required:    Optional[Boolean] = Unset )

  case class Prompt
    ( name:        Text,
      title:       Optional[Text]                 = Unset,
      icons:       Optional[List[Icon]]           = Unset,
      description: Optional[Text]                 = Unset,
      arguments:   Optional[List[PromptArgument]] = Unset,
      _meta:       Optional[Json]                 = Unset )

  case class Argument(name: Text, value: Text)

  object Reference:
    import dynamicAccess.dynamicJson

    private val typeTag = Json.discriminatedUnion[Reference](t"type")

    given encodable: Reference is Json.Encodable = Json.Encodable({ () => Morphology.Any }):
      case ref: PromptReference           => typeTag.rewrite(t"ref/prompt", ref.in[Json])
      case ref: ResourceTemplateReference => typeTag.rewrite(t"ref/resource", ref.in[Json])

    given decodable: Tactic[Json.Error] => Reference is Json.Decodable =
      Json.Decodable(Morphology.Any): json =>
        json.`type`.as[Text].s match
          case "ref/prompt"   => json.as[PromptReference]
          case "ref/resource" => json.as[ResourceTemplateReference]
          case _              => abort(Json.Error(Json.Error.Reason.OutOfRange))

  sealed trait Reference

  case class PromptReference(name: Text, title: Optional[Text] = Unset) extends Reference
  case class ResourceTemplateReference(uri: Text) extends Reference
  case class PromptMessage(role: Role, content: ContentBlock)
  case class GetPrompt(description: Optional[Text] = Unset, messages: List[PromptMessage] = Nil)

  case class CallTool
    ( content:           List[ContentBlock] = Nil,
      structuredContent: Optional[Json]     = Unset,
      isError:           Optional[Boolean]  = Unset )

  case class ListTools(nextCursor: Optional[Cursor] = Unset, tools: List[Tool] = Nil)
  case class ListRoots(roots: List[Root] = Nil)
  case class Root(uri: Text, name: Optional[Text] = Unset, _meta: Optional[Json] = Unset)
  derives Discernible

  case class Tool
    ( name:         Text,
      inputSchema:  JsonSchema,
      outputSchema: Optional[JsonSchema]      = Unset,
      title:        Optional[Text]            = Unset,
      icons:        Optional[List[Icon]]      = Unset,
      description:  Optional[Text]            = Unset,
      execution:    Optional[ToolExecution]   = Unset,
      annotations:  Optional[ToolAnnotations] = Unset,
      _meta:        Optional[Json]            = Unset )

  case class ToolExecution(taskSupport: Optional[TaskSupport] = Unset)

  case class ToolAnnotations
    ( title:           Optional[Text]    = Unset,
      readOnlyHint:    Optional[Boolean] = Unset,
      destructiveHint: Optional[Boolean] = Unset,
      idempotentHint:  Optional[Boolean] = Unset,
      openWorldHint:   Optional[Boolean] = Unset )

  case class ToolChoice(mode: Optional[Mode] = Unset)

  object Mode:
    given encodable: Mode is Json.Encodable = Json.Encodable({ () => Morphology.Str }):
      case Mode.Auto     => t"auto".in[Json]
      case Mode.Required => t"required".in[Json]
      case Mode.None     => t"none".in[Json]

    given decodable: Tactic[Json.Error] => Mode is Json.Decodable =
      Json.Decodable(Morphology.Str): json =>
        json.as[Text] match
          case t"auto"     => Mode.Auto
          case t"required" => Mode.Required
          case t"none"     => Mode.None
          case _           => abort(Json.Error(Json.Error.Reason.OutOfRange))

  enum Mode:
    case Auto, Required, None

  case class SamplingMessage
    ( role: Role, content: List[SamplingMessageContentBlock], _meta: Optional[Json] = Unset )

  // Previously a sealed marker trait, but three of its members now live in `object Content`
  // (shared with ACP), and a class cannot extend a trait defined in a component it precedes; a
  // union type expresses the same closed set. Its codecs cannot live in a companion (an alias
  // has none, and implicit scope dealiases past it), so they anchor in `object ToolUseContent`:
  // the implicit scope of a union includes the companions of its members, and `ToolUseContent`
  // is the first member owned by this component.
  type SamplingMessageContentBlock =
    TextContent | ImageContent | AudioContent | ToolUseContent | ToolResultContent

  object ToolUseContent:
    import dynamicAccess.dynamicJson

    private val typeTag = Json.discriminatedUnion[SamplingMessageContentBlock](t"type")

    given encodable: SamplingMessageContentBlock is Json.Encodable =
      Json.Encodable({ () => Morphology.Any }):
        case content: TextContent       => typeTag.rewrite(t"text",        content.in[Json])
        case content: ImageContent      => typeTag.rewrite(t"image",       content.in[Json])
        case content: AudioContent      => typeTag.rewrite(t"audio",       content.in[Json])
        case content: ToolUseContent    => typeTag.rewrite(t"tool_use",    content.in[Json])
        case content: ToolResultContent => typeTag.rewrite(t"tool_result", content.in[Json])

    given decodable: Tactic[Json.Error] => SamplingMessageContentBlock is Json.Decodable =
      Json.Decodable(Morphology.Any): json =>
        json.`type`.as[Text].s match
          case "text"        => json.as[TextContent]
          case "image"       => json.as[ImageContent]
          case "audio"       => json.as[AudioContent]
          case "tool_use"    => json.as[ToolUseContent]
          case "tool_result" => json.as[ToolResultContent]
          case _             => abort(Json.Error(Json.Error.Reason.OutOfRange))

  case class ModelPreferences
    ( hints:                Optional[List[ModelHint]] = Unset,
      costPriority:         Optional[Double]          = Unset,
      speedPriority:        Optional[Double]          = Unset,
      intelligencePriority: Optional[Double]          = Unset )

  case class ModelHint(name: Optional[Text] = Unset)

  case class ToolUseContent(id: Text, name: Text, input: Json) derives Discernible

  case class ToolResultContent
    ( toolUseId:         Text,
      content:           List[ContentBlock] = Nil,
      structuredContent: Optional[Json]     = Unset,
      isError:           Optional[Boolean]  = Unset )

  case class CreateMessage
    ( role:       Role,
      content:    List[SamplingMessageContentBlock],
      model:      Text,
      stopReason: Optional[Text]                    = Unset )

  case class Task
    ( taskId:        Text,
      status:        TaskStatus,
      statusMessage: Optional[Text] = Unset,
      createdAt:     Text,
      lastUpdatedAt: Text,
      ttl:           Optional[Int]  = Unset,
      pollInterval:  Optional[Int]  = Unset )

  case class CreateTaskResult(task: Task)

  object ElicitAction:
    given encodable: ElicitAction is Json.Encodable = Json.Encodable({ () => Morphology.Str }):
      case ElicitAction.Accept  => t"accept".in[Json]
      case ElicitAction.Decline => t"decline".in[Json]
      case ElicitAction.Cancel  => t"cancel".in[Json]

    given decodable: Tactic[Json.Error] => ElicitAction is Json.Decodable =
      Json.Decodable(Morphology.Str): json =>
        json.as[Text] match
          case t"accept"  => ElicitAction.Accept
          case t"decline" => ElicitAction.Decline
          case t"cancel"  => ElicitAction.Cancel
          case _          => abort(Json.Error(Json.Error.Reason.OutOfRange))

  enum ElicitAction derives Discernible:
    case Accept, Decline, Cancel

  case class ElicitResult(action: ElicitAction, content: Optional[Json] = Unset) derives Discernible

  sealed trait ElicitRequest

  case class ElicitRequestForm
    ( message:         Text,
      requestedSchema: Json,
      mode:            Optional[Text] = Unset )
  extends ElicitRequest

  case class ElicitRequestUrl
    ( mode:          Text,
      message:       Text,
      elicitationId: Text,
      url:           Text )
  extends ElicitRequest

  case class ElicitationComplete(elicitationId: Text)

  trait Api extends JsonRpc:
    type Origin = Mcp.Client

    @rpc
    def ping(): Unit

    @rpc
    def initialize
      ( protocolVersion: Text,
        capabilities:    ClientCapabilities,
        clientInfo:      Implementation,
        _meta:           Optional[Json] )
    :   Initialize

    @rpc
    def `completion/complete`
      ( ref:      Reference,
        argument: Argument,
        context:  Optional[Context],
        _meta:    Optional[Json] )
    :   Complete

    @rpc
    def `logging/setLevel`(level: LoggingLevel, _meta: Optional[Json]): Unit

    @rpc
    def `prompts/get`(name: Text, arguments: Optional[Map[Text, Text]], _meta: Optional[Json])
    :   GetPrompt

    @rpc
    def `prompts/list`(cursor: Optional[Cursor], _meta: Optional[Json]): ListPrompts

    @rpc
    def `resources/list`(cursor: Optional[Cursor], _meta: Optional[Json]): ListResources

    @rpc
    def `resources/templates/list`(cursor: Optional[Cursor], _meta: Optional[Json])
    :   ListResourceTemplates

    @rpc
    def `resources/read`(uri: Text, _meta: Optional[Json]): ReadResource

    @rpc
    def `resources/subscribe`(uri: Text, _meta: Optional[Json]): Unit

    @rpc
    def `resources/unsubscribe`(uri: Text, _meta: Optional[Json]): Unit

    @rpc
    def `tools/call`(name: Text, arguments: Json, _meta: Optional[Json]): CallTool

    @rpc
    def `tools/list`(_meta: Optional[Json]): ListTools

    @rpc
    def `tasks/get`(taskId: Text, _meta: Optional[Json]): Task

    @rpc
    def `tasks/result`(taskId: Text, _meta: Optional[Json]): Map[Text, Json]

    @rpc
    def `tasks/list`(_meta: Optional[Json]): ListTasks

    @rpc
    def `tasks/cancel`(taskId: Text, _meta: Optional[Json]): Task

    @rpc
    def `notifications/cancelled`
      ( requestId: Optional[TextInt],
        reason:    Optional[Text],
        _meta:     Optional[Json] )
    :   Unit

    @rpc
    def `notifications/progress`
      ( progressToken: TextInt,
        progress:      Double,
        total:         Optional[Double],
        message:       Optional[Text],
        _meta:         Optional[Json] )
    :   Unit

    @rpc
    def `notifications/initialized`(_meta: Optional[Json]): Unit

    @rpc
    def `notifications/roots/list_changed`(_meta: Optional[Json]): Unit

    @rpc
    def `notifications/tasks/status`
      ( taskId:        Text,
        status:        TaskStatus,
        statusMessage: Optional[Text],
        createdAt:     Text,
        lastUpdatedAt: Text,
        ttl:           Optional[Int],
        pollInterval:  Optional[Int],
        _meta:         Optional[Json] )
    :   Unit

    @rpc
    def `notifications/resources/list_changed`(_meta: Optional[Json]): Unit

    @rpc
    def `notifications/resources/updated`(uri: Text, _meta: Optional[Json]): Unit

    @rpc
    def `notifications/prompts/list_changed`(_meta: Optional[Json]): Unit

    @rpc
    def `notifications/tools/list_changed`(_meta: Optional[Json]): Unit

    @rpc
    def `notifications/message`
      ( level: LoggingLevel, logger: Optional[Text], data: Json, _meta: Optional[Json] )
    :   Unit

  object Interface:
    private val cache: Registry.Shared[Text, Interface] = Registry.Shared()

    // Sse values are records, so the interface streams on the boxed medium.
    given streamable: Interface is Streamable by Array[Sse] over zephyrine.Credit =
      interface => zephyrine.Stream(interface.stream.map(Array(_)))


    inline def apply(sessionId: Text, server: Mcp.Server from Mcp.Client)
      ( using spec: server.type is Mcp.Specification )
    :   Interface =

      cache(_.establish(sessionId)(new Interface(sessionId, server, spec)))

    // Forgets the interface of a terminated session, ending its event stream so that an open
    // `GET` finishes. Answers whether there was one.
    private[synesthesia] def evict(sessionId: Text): Boolean =
      val evicted = cache: cache =>
        cache.pull(sessionId, Unset)

      evicted.lay(false): interface =>
        interface.stop()
        true

  class Interface
    (     sessionId: Text,
      val server:    Mcp.Server from Mcp.Client,
      val spec:      server.type is Mcp.Specification )
  extends Api:

    protected var loggingLevel: LoggingLevel = LoggingLevel.Info

    def ping(): Unit = ()

    def initialize
      ( protocolVersion: Text,
        capabilities:    ClientCapabilities,
        clientInfo:      Implementation,
        _meta:           Optional[Json] )
    :   Initialize =

      Initialize
        ( version,
          ServerCapabilities(),
          Implementation(server.name, version = server.version.encode),
          server.description )

    def `completion/complete`
      ( ref:      Reference,
        argument: Argument,
        context:  Optional[Context],
        _meta:    Optional[Json] )
    :   Complete =

      ???


    def `logging/setLevel`(level: LoggingLevel, _meta: Optional[Json]): Unit =
      loggingLevel = level

    def `prompts/get`(name: Text, arguments: Optional[Map[Text, Text]], _meta: Optional[Json])
    :   GetPrompt =

      // The RPC proxy's awaits are scoped to this call, so it runs under its own supervision.
      // The service's methods declare no tactic: a supervision failure throws in place, for the
      // dispatcher's catch, which answers it as an internal error.
      import threads.platformThreads
      import probates.cancelProbate
      given Tactic[Async.Error] = Tactic.Throw()

      val messages = supervise(spec.invokePrompt(server, client, name, arguments.or(Map()))).map:
        case Discourse.Human(message) => PromptMessage(Role.User, TextContent(message))
        case Discourse.Agent(message) => PromptMessage(Role.Assistant, TextContent(message))

      GetPrompt(Unset, messages)

    def `prompts/list`(cursor: Optional[Cursor], _meta: Optional[Json]): ListPrompts =
      ListPrompts(prompts = spec.prompts())

    def `resources/list`(cursor: Optional[Cursor], _meta: Optional[Json]): ListResources =
      ListResources(resources = spec.resources())

    def `resources/templates/list`(cursor: Optional[Cursor], _meta: Optional[Json])
    :   ListResourceTemplates =

      ???


    def `resources/read`(uri: Text, _meta: Optional[Json]): ReadResource =
      ReadResource(List(spec.invokeResource(server, uri)))

    def `resources/subscribe`(uri: Text, _meta: Optional[Json]): Unit = ???

    def `resources/unsubscribe`(uri: Text, _meta: Optional[Json]): Unit = ???

    def `tools/call`(name: Text, arguments: Json, _meta: Optional[Json]): CallTool =
      // The RPC proxy's awaits are scoped to this call, so it runs under its own supervision.
      import threads.platformThreads
      import formatting.compactJsonFormatting

      // A tool's own failure is a result the model can read (`isError`), distinct from a
      // protocol failure: an unknown tool or a missing parameter is still a JSON-RPC error. As
      // in `prompts/get`, the method declares no tactic: a supervision failure throws in place
      // for the dispatcher's catch, and a protocol failure is rethrown the same way.
      given Tactic[Async.Error] = Tactic.Throw()
      import probates.cancelProbate

      try
        val result = supervise(spec.invokeTool(server, client, name, arguments))
        CallTool(content = List(TextContent(result.show)), structuredContent = result)
      catch
        case error: Mcp.Error     => Tactic.Throw[Mcp.Error]().abort(error)
        case error: JsonRpc.Error => Tactic.Throw[JsonRpc.Error]().abort(error)

        case Survivable(error) =>
          CallTool(content = List(TextContent(error.gist)), isError = true)

    def `tools/list`(_meta: Optional[Json]): ListTools =
      ListTools(tools = spec.tools())

    def `tasks/get`(taskId: Text, _meta: Optional[Json]): Task = ???

    def `tasks/result`(taskId: Text, _meta: Optional[Json]): Map[Text, Json] = ???

    def `tasks/list`(_meta: Optional[Json]): ListTasks = ListTasks(tasks = Nil)

    def `notifications/cancelled`
      ( requestId: Optional[TextInt], reason: Optional[Text], _meta: Optional[Json] )
    :   Unit =

      ()


    def `notifications/progress`
      ( progressToken: TextInt,
        progress:      Double,
        total:         Optional[Double],
        message:       Optional[Text],
        _meta:         Optional[Json] )
    :   Unit =

      ()


    def `notifications/initialized`(_meta: Optional[Json]): Unit = ()

    def `notifications/resources/list_changed`(_meta: Optional[Json]): Unit = ???

    def `notifications/resources/updated`(uri: Text, _meta: Optional[Json]): Unit = ???

    def `tasks/cancel`(taskId: Text, _meta: Optional[Json]): Task = ???

    def `notifications/roots/list_changed`(_meta: Optional[Json]): Unit = ???

    def `notifications/tasks/status`
      ( taskId:        Text,
        status:        TaskStatus,
        statusMessage: Optional[Text],
        createdAt:     Text,
        lastUpdatedAt: Text,
        ttl:           Optional[Int],
        pollInterval:  Optional[Int],
        _meta:         Optional[Json] )
    :   Unit = ???

    def `notifications/prompts/list_changed`(_meta: Optional[Json]): Unit = ???

    def `notifications/tools/list_changed`(_meta: Optional[Json]): Unit = ???

    def `notifications/message`
      ( level: LoggingLevel, logger: Optional[Text], data: Json, _meta: Optional[Json] )
    :   Unit =

      ???

  // McpClient → Mcp.Client
  trait Client extends Findable:

    @rpc
    protected def ping(): Unit

    // @rpc
    // protected def `sampling/createMessage`
    //   ( task:             Optional[TaskMetadata],
    //     messages:         List[SamplingMessage],
    //     modelPreferences: Optional[ModelPreferences],
    //     systemPrompt:     Optional[Text],
    //     includeContext:   Optional[Text],
    //     temperature:      Optional[Double],
    //     maxTokens:        Optional[Int],
    //     stopSequences:    Optional[List[Text]],
    //     metadata:         Optional[Json],
    //     tools:            Optional[List[Tool]],
    //     toolChoice:       Optional[ToolChoice] )
    // : CreateMessage

    // @rpc
    // protected def `roots/list`(): ListRoots

    @rpc
    protected def `notifications/message`
      ( level: LoggingLevel, logger: Optional[Text], data: Json )
    :   Unit

    @rpc
    protected def `elicitation/create`
      ( mode:            Optional[Text],
        message:         Text,
        requestedSchema: Json )
    :   Json

    def log(message: Text): Unit =
      `notifications/message`(LoggingLevel.Info, "updates", Map("message" -> message).in[Json])

    def elicit[result: Schematic over JsonSchema](message: Text): Json =
      `elicitation/create`(t"form", message, result.schema().in[Json])

    def sample(message: Text): Unit = ???

  // McpSpecification → Mcp.Specification
  object Specification:
    inline given mcpSpecification: [server <: Mcp.Server] => server is Mcp.Specification =
      ${synesthesia.internal.spec[server]}

  trait Specification extends Typeclass:
    def tools(): List[Mcp.Tool]
    def resources(): List[Mcp.Resource]
    def prompts(): List[Mcp.Prompt]
    def invokeTool(target: Self, client: Mcp.Client, method: Text, params: Json): Json
    def invokeResource(target: Self, method: Text): Mcp.Contents

    def invokePrompt(target: Self, client: Mcp.Client, method: Text, params: Map[Text, Text])
    :   List[Discourse]

  // McpServer -> Mcp.Server
  trait Server():
    import Mcp.*

    private val sessions: Registry.Shared[Text, Session] = Registry.Shared()
    private val sessionsMutex: Mutex = Mutex()

    type Session <: Mcp.Session
    type Origin = Mcp.Client

    def session(id: Text): Session = sessionsMutex:
      sessions(_.at(id)).or:
        val session = initialize()
        sessions(_(id) = session)
        session

    // Ends a session, forgetting its state and its interface together, since an interface is only
    // meaningful while its session exists. Answers whether the session was known.
    def terminate(id: Text): Boolean =
      val interface = Mcp.Interface.evict(id)
      sessions(_.remove(id)) || interface

    def initialize(): Session

    private given mcpSessionId: ("mcpSessionId" is Directive of Text) = identity(_)

    def serve(using this.type is Mcp.Specification, Monitor, Probate, Online, Http.Request)
    :   Http.Response =

      recover:
        case error @ JsonRpc.Error(_, _, _) =>
          import hieroglyph.codepages.utf8Codepage
          Http.Response(Unfulfilled(t"JSON-RPC error: ${error.message.text}"))

      . protect:
          request.method match
            // A client ends its session with `DELETE` (MCP's Streamable HTTP transport), and
            // nothing else would ever evict it: 204 for a session that existed, 404 for one that
            // did not, and 400 for a request that names none.
            case Http.Delete =>
              request.headers.mcpSessionId.head.lay(Http.Response(Http.BadRequest)()): id =>
                if terminate(id) then Http.Response(Http.NoContent)()
                else Http.Response(Http.NotFound)()

            case _ =>
              val sessionId =
                request.headers.mcpSessionId.head.or:
                  Uuid()(using capricious.Random.secure).in[Text]

              val interface: Mcp.Interface = Mcp.Interface(sessionId, this)
              Mcp.send(sessionId, this, interface)(JsonRpc.serve(interface))

    def name: Text
    def description: Text
    def version: Semver
    def prompts: List[Prompt]

  // McpSession -> Mcp.Session
  trait Session

  // McpError → Mcp.Error
  object Error:
    enum Reason(val number: Int) extends Clarification derives Discernible:
      case UnknownMethod    extends Reason(1)
      case UnknownResource  extends Reason(2)
      case MissingParameter extends Reason(3)

    given communicable: Reason is Communicable =
      case Reason.UnknownMethod =>
        m"the method name does not match any registered tool or prompt"

      case Reason.UnknownResource  => m"the URI does not match any registered resource"
      case Reason.MissingParameter => m"a required parameter was not present in the input"

  case class Error(reason: Mcp.Error.Reason)(using Diagnostics)
  extends fulminate.Error(124, 1, reason.number)(m"the MCP operation failed because $reason")
