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
import scala.collection.immutable.Seq
import scala.quoted.{Expr, Quotes}

import anticipation.*
import contingency.*
import denominative.*
import distillate.*
import fulminate.*
import gigantism.*
import gossamer.*
import jacinta.*
import monotonous.*
import prepositional.*
import rudiments.*
import spectacular.*
import symbolism.*
import turbulence.*
import vacuous.*
import zephyrine.*

object internal:
  def prompt(context: Term of StringContext, arguments0: Term of Seq[Any], human: Boolean)
    ( using Quotes )
  :   Term of (? <: Discourse) =

    val parts: List[String] =
      context.value.or(halt(m"the interpolated string is not a literal")).parts.to(List)

    val arguments = arguments0.absolve match case Term.Varargs(arguments) => arguments

    // Hoisted from the `map` below: a quote (with its implicit summons) inside a combinator
    // lambda in a macro risks the `wildApprox` crash.
    def encode(value: Term of Any): Term of Text =
      value.absolve match
        case '{$argument: argument} =>
          val showable = Term.summon[argument is Showable].or:
            halt(m"could not find a contextual `${Type[argument].show} is Showable` instance")

          '{$showable.text($argument)}

    val insertions = arguments.map(encode)

    def concatenate(insertions: List[Term of Text], parts: List[String], done: Term of String)
    :   Term of String =

      insertions.absolve match
        case insertion :: insertions2 => parts.absolve match
          case part :: parts2 =>
            concatenate(insertions2, parts2, '{$done+$insertion+${Term(part)}})

        case _ => done

    val result = parts.absolve match
      case head :: tail => concatenate(insertions, tail, Term(head))

    if human then '{Discourse.Human($result.tt)} else '{Discourse.Agent($result.tt)}


  def spec[interface: Lucid](using Quotes): Term of (interface is Mcp.Specification) =
    val interfaceClass: Symbol.Class =
      Type[interface].classSymbol.or(halt(m"${Type[interface].show} is not a class or a trait"))

    // A method's annotations, and those of the methods it overrides.
    def annotations(method: Symbol.Method): List[Term] =
      method.annotations + method.overridden.bind(_.annotations)

    // The first annotation of a given type among some.
    def first[kind: Lucid](annotations: List[Term]): Optional[Term of kind] =
      annotations.filter(_.tpe <:< Type[kind]) match
        case found :: _ => found.narrow[kind]
        case _          => Unset

    def annotated[kind: Lucid]: List[Symbol.Method] = interfaceClass.ownMethods.filter: method =>
      first[kind](annotations(method)).present

    val toolMethods: List[Symbol.Method] = annotated[tool]
    val promptMethods: List[Symbol.Method] = annotated[prompt]
    val resourceMethods: List[Symbol.Method] = annotated[resource]

    val jsonErrors = Term.summon[Tactic[Json.Error]].or:
      halt(m"could not find a contextual `Tactic[Json.Error]` instance")

    val mcpErrors = Term.summon[Tactic[Mcp.Error]].or:
      halt(m"could not find a contextual `Tactic[Mcp.Error]` instance")

    // The parameters of a method's first clause, if it has one.
    def parameters(method: Symbol.Method): List[Symbol.Field] = method.parameters match
      case first :: _ => first
      case _          => Nil

    // The type a method returns, once its parameters — in one clause or two — are applied.
    def resultOf(method: Symbol.Method): Type = method.info match
      case Type.Method(_, Type.Method(_, result)) => result
      case Type.Method(_, result)                 => result
      case result                                 => result

    // A parameter is required in the input schema unless its type admits `Unset` or it has a
    // default argument; a missing one is then `Unset` or the default, rather than an error.
    def admitsUnset(parameter: Symbol.Field): Boolean = Type[Unset.type] <:< parameter.info

    def defaultGetter(method: Symbol.Method, parameter: Symbol.Field, index: Int)
    :   Optional[Symbol.Method] =

      if !parameter.defaulted then Unset else
        val name: Text = (method.name.s+"$default$"+(index + 1)).tt

        interfaceClass.methods.filter(_.name == name) match
          case getter :: _ => getter
          case _           => Unset

    def text(name: Text): Term of Text = '{${Term(name.s)}.tt}

    // What a method is said to be about, and its title, by its annotations.
    def described(annotations: List[Term]): Term of (? <: Optional[Text]) =
      first[about](annotations).lay[Term of (? <: Optional[Text])]('{Unset}): about =>
        '{$about.text}

    def titled(annotations: List[Term]): Term of (? <: Optional[Text]) =
      first[title](annotations).lay[Term of (? <: Optional[Text])]('{Unset}): title =>
        '{$title.text}

    // The URIs that `@ui` annotations on tools name: a resource at one of them is the app's
    // user interface, and is served with the MCP-app profile unless its MIME type is given.
    val uiUris: List[Term of Text] = toolMethods.bind: method =>
      annotations(method).filter(_.tpe <:< Type[ui]).map: annotation =>
        val uri: Term of Text = '{${annotation.narrow[ui]}.uri}
        uri

    // This has been written as a partial function because the more natural way of writing it,
    // by including `target` as a lambda variable, causes the compiler to emit bad bytecode.
    // (It stays an `Expr`, as the next two do: a function's type cannot be a `Term`'s topic.)
    val toolInvocation: Expr[interface ~> ((Text, Json, Mcp.Client) => Json)] =
      ' {
          {
            case target: `interface` =>
              (method: Text, input: Json, client: Mcp.Client) =>
                given Tactic[Json.Error] = $jsonErrors

                val request = input.as[Map[Text, Json]]

                $ {
                    val cases: List[Term.Case] = toolMethods.map: method =>
                      val arguments: List[Term] =
                        parameters(method).indexed.map: (parameter, index) =>
                          parameter.info.absolve match
                            case '[param] =>
                              val decodable = Term.summon[param is Json.Decodable].or:
                                halt:
                                  m"""
                                    could not find a contextual `${Type[param].show} is Decodable
                                    in Json` instance for the parameter ${parameter.name} of
                                    ${method.name}
                                  """

                              val fallback: Term of (? <: param) =
                                defaultGetter(method, parameter, index.n0) match
                                  case Symbol.Method(getter) =>
                                    'target.term.select(getter).narrow[param]

                                  case _ =>
                                    if admitsUnset(parameter) then '{Unset}.term.narrow[param] else
                                      ' {
                                          abort(Mcp.Error(Mcp.Error.Reason.MissingParameter))
                                            ( using $mcpErrors )
                                        }

                              val argument: Term =
                                ' {
                                    request.at(${text(parameter.name)}) match
                                      case Unset      => $fallback
                                      case json: Json => $decodable.decoded(json)
                                  }

                              argument

                      val application: Term = List.size(method.parameters) match
                        case 1 => Term.Apply('target.term.select(method), arguments*)

                        case 2 =>
                          Term.Apply
                            ( Term.Apply('target.term.select(method), arguments*),
                              'client.untyped )

                        case _ =>
                          halt:
                            m"""
                              MCP tool definitions should have exactly one explicit parameter block
                              and optionally one contextual parameter block
                            """

                      val rhs: Term = resultOf(method).absolve match
                        case '[result] =>
                          val encoder = Term.summon[result is Encodable in Json].or:
                            halt:
                              m"""
                                could not find a contextual `${Type[result].show} is Encodable in
                                Json` instance for the return type of ${method.name}
                              """

                          ' {
                              val output =
                                Map
                                  ( t"result" ->
                                    $encoder.encode(${application.narrow[result]}) )

                              output.in[Json]
                            }

                      Term.Case(Pattern.Value(Term(method.name.s)), rhs)

                    val wildcard: Term.Case =
                      Term.Case
                        ( Pattern.Wildcard(),
                          '{abort(Mcp.Error(Mcp.Error.Reason.UnknownMethod))(using $mcpErrors)} )

                    Term.Match('method.term, cases + List(wildcard)).narrow[Json]
                  }
            }
        }

    // This has been written as a partial function because the more natural way of writing it,
    // by including `target` as a lambda variable, causes the compiler to emit bad bytecode.
    val promptInvocation
    :   Expr[interface ~> ((Text, Map[Text, Text], Mcp.Client) => List[Discourse])] =

      ' {
          {
            case target: `interface` =>
              (method: Text, input: Map[Text, Text], client: Mcp.Client) =>
                given Tactic[Json.Error] = $jsonErrors

                $ {
                    val cases: List[Term.Case] = promptMethods.map: method =>
                      val arguments: List[Term] = parameters(method).map: parameter =>
                        parameter.info.absolve match
                          case '[param] =>
                            val decodable = Term.summon[param is Decodable in Text].or:
                              halt:
                                m"""
                                  could not find a contextual `${Type[param].show} is Decodable in
                                  Text` instance for the parameter ${parameter.name} of
                                  ${method.name}
                                """

                            val argument: Term =
                              ' {
                                  input.at(${text(parameter.name)}) match
                                    case text: Text => $decodable.decoded(text)

                                    case Unset =>
                                      abort(Mcp.Error(Mcp.Error.Reason.MissingParameter))
                                        ( using $mcpErrors )
                                }

                            argument

                      val application: Term = List.size(method.parameters) match
                        case 0 => 'target.term.select(method)
                        case 1 => Term.Apply('target.term.select(method), arguments*)

                        case 2 =>
                          Term.Apply
                            ( Term.Apply('target.term.select(method), arguments*),
                              'client.untyped )

                        case _ => halt:
                          m"MCP prompt definitions should have exactly one explicit parameter block"

                      resultOf(method).absolve match
                        case '[List[Discourse]] =>

                        case '[result] => halt:
                          m"""
                            the MCP prompt method returns ${Type[result].show}, but it must
                            return `List[Discourse]`
                          """

                      Term.Case(Pattern.Value(Term(method.name.s)), application)

                    val wildcard: Term.Case =
                      Term.Case
                        ( Pattern.Wildcard(),
                          '{abort(Mcp.Error(Mcp.Error.Reason.UnknownMethod))(using $mcpErrors)} )

                    Term.Match('method.term, cases + List(wildcard)).narrow[List[Discourse]]
                  }
            }
        }

    val resourceInvocation: Expr[interface ~> (Text => Mcp.Contents)] =
      ' {
          {
            case target: `interface` =>
              (uri: Text) =>
                $ {
                    type Contents = Term of (? <: Mcp.Contents)

                    val cases: List[(Term of Text, Contents)] = resourceMethods.map: method =>
                      if !method.parameters.nil
                      then halt(m"MCP resource methods cannot have any parameters")

                      method.info.widen.absolve match
                        case '[result] =>
                          val value = 'target.term.select(method).narrow[result]

                          val annotation: Term of resource =
                            first[resource](annotations(method)).or:
                              halt(m"the method ${method.name} is not annotated as a resource")

                          val uri: Term of Text = '{$annotation.uri}

                          // The resource's own MIME type, or the MCP-app profile for a tool's
                          // user interface, or the plainest type for its form.
                          def mimeType(plain: Term of Text): Term of Text =
                            ' {
                                ($annotation.mimeType: Optional[Text]).or:
                                  if List(${Term.varargs[Text](uiUris)}*).exists(_ == $uri)
                                  then t"text/html;profile=mcp-app"
                                  else $plain
                              }

                          // The aggregation is spelled out rather than bound as a given for
                          // `read`: the streamable captures the expansion site's tactic, which a
                          // pure given binding would reject under capture checking.
                          def textual
                            ( streamable: Term of (? <: result is Streamable by Text over Credit) )
                          :   Contents =

                            val aggregable = Term.summon[Text is Aggregable by Text].or:
                              halt(m"could not find a contextual `Text is Aggregable by Text`")

                            ' {
                                Mcp.Contents:
                                  Mcp.TextResourceContents
                                    ( $uri,
                                      mimeType = ${mimeType('{t"text/plain"})},
                                      text     = $aggregable.accept($streamable.stream($value)) )
                              }

                          def binary
                            ( streamable: Term of (? <: result is Streamable by Data over Credit) )
                          :   Contents =

                            val aggregable = Term.summon[Data is Aggregable by Data].or:
                              halt(m"could not find a contextual `Data is Aggregable by Data`")

                            ' {
                                import alphabets.base64Standard

                                Mcp.Contents:
                                  Mcp.BlobResourceContents
                                    ( $uri,
                                      mimeType = ${mimeType('{t"application/octet-stream"})},
                                      blob     =
                                        $aggregable.accept($streamable.stream($value))
                                        . serialize[Base64] )
                              }

                          def data: Contents =
                            Term.summon[result is Streamable by Data over Credit].let(binary(_)).or:
                              halt:
                                m"""
                                  there was no contextual ${Type[result is Streamable].show}
                                  instance for the return type of ${method.name}
                                """

                          val rhs: Contents =
                            Term.summon[result is Streamable by Text over Credit]
                            . lay(data)(textual(_))

                          (uri, rhs)

                    val initial: Contents =
                      ' {
                          provide[Tactic[Mcp.Error]]
                            ( abort(Mcp.Error(Mcp.Error.Reason.UnknownResource)) )
                        }

                    cases.fold(initial): (otherwise, entry) =>
                      '{(if uri == ${entry(0)} then ${entry(1)} else $otherwise): Mcp.Contents}
                  }
            }
        }

    val toolEntries: List[Term of Mcp.Tool] = toolMethods.map: method =>
      val allAnnotations = annotations(method)
      val about = described(allAnnotations)
      val title = titled(allAnnotations)

      // The tool's `_meta`, naming the resource that is its user interface, if it has one. The
      // list literal is ascribed: its own type is populated, which no JSON encoder covers.
      val uiJson: Term of (? <: Optional[Json]) =
        first[ui](allAnnotations).lay[Term of (? <: Optional[Json])]('{Unset}): annotation =>
          ' {
              val ui =
                Map
                  ( t"visibility"  -> (List(t"model", t"app"): List[Text]).in[Json],
                    t"resourceUri" -> $annotation.uri.in[Json] )

              Map(t"ui" -> ui.in[Json]).in[Json]
            }

      val required: List[Term of Text] =
        parameters(method).indexed
        . filter: (parameter, index) =>
            !admitsUnset(parameter) && defaultGetter(method, parameter, index.n0).absent

        . map { (parameter, _) => text(parameter.name) }

      val properties: List[Term of (Text, JsonSchema)] = parameters(method).map: parameter =>
        parameter.info.absolve match
          case '[param] =>
            val schematic = Term.summon[param is Schematic over JsonSchema].or:
              halt(m"There was no JSON schema for ${parameter.name}")

            val schema: Term of JsonSchema =
              first[synesthesia.about](parameter.annotations)
              . lay[Term of JsonSchema]('{$schematic.schema()}): about =>
                  '{$schematic.schema().`description_=`($about.text)}

            val property: Term of (Text, JsonSchema) = '{(${text(parameter.name)}, $schema)}
            property

      resultOf(method).absolve match
        case '[result] =>
          val schematic = Term.summon[result is Schematic over JsonSchema].or:
            halt:
              m"""
                there was no contextual ${Type[result is Schematic over JsonSchema].show}
                instance for the return type of ${method.name}
              """

          val entry: Term of Mcp.Tool =
            ' {
                val inputSchema =
                  JsonSchema.Object
                    ( properties = Map(${Term.varargs[(Text, JsonSchema)](properties)}*),
                      required   = List(${Term.varargs[Text](required)}*) )

                val outputSchema =
                  JsonSchema.Object
                    ( properties = Map(t"result" -> $schematic.schema()),
                      required   = List(t"result") )

                Mcp.Tool
                  ( name         = ${text(method.name)},
                    title        = $title,
                    description  = $about,
                    inputSchema  = inputSchema,
                    outputSchema = outputSchema,
                    _meta        = $uiJson )
              }

          entry

    val promptEntries: List[Term of Mcp.Prompt] = promptMethods.map: method =>
      val allAnnotations = annotations(method)
      val about = described(allAnnotations)
      val title = titled(allAnnotations)

      val arguments: List[Term of Mcp.PromptArgument] = parameters(method).map: parameter =>
        val title = titled(parameter.annotations)
        val about = described(parameter.annotations)

        val argument: Term of Mcp.PromptArgument =
          '{Mcp.PromptArgument(${text(parameter.name)}, $title, $about)}

        argument

      val entry: Term of Mcp.Prompt =
        ' {
            Mcp.Prompt
              ( name         = ${text(method.name)},
                title        = $title,
                description  = $about,
                arguments    =
                  $ {
                      if arguments.nil then '{Unset}
                      else '{List(${Term.varargs[Mcp.PromptArgument](arguments)}*)}
                    } )
          }

      entry

    val resourceEntries: List[Term of Mcp.Resource] = resourceMethods.map: method =>
      val allAnnotations = annotations(method)

      val annotation: Term of resource = first[resource](allAnnotations).or:
        halt(m"the method ${method.name} is not annotated as a resource")

      val uri: Term of Text = '{$annotation.uri}
      val about = described(allAnnotations)
      val title = titled(allAnnotations)

      if !method.parameters.nil then halt(m"MCP resource methods cannot have any parameters")

      def entry(plain: Term of Text): Term of Mcp.Resource =
        ' {
            Mcp.Resource
              ( name        = ${text(method.name)},
                uri         = $uri,
                title       = $title,
                description = $about,
                mimeType    =
                  ($annotation.mimeType: Optional[Text]).or:
                    if List(${Term.varargs[Text](uiUris)}*).exists(_ == $uri)
                    then t"text/html;profile=mcp-app"
                    else $plain )
          }

      method.info.widen.absolve match
        case '[result] =>
          if Term.summon[result is Streamable by Text].present then entry('{t"text/plain"})
          else if Term.summon[result is Streamable by Data].present
          then entry('{t"application/octet-stream"})
          else halt:
            m"""
              there was no contextual ${Type[result is Streamable].show} instance for the
              return type of ${method.name}
            """

    ' {
        new Mcp.Specification:
          type Self = interface
          def tools(): List[Mcp.Tool] = List(${Term.varargs[Mcp.Tool](toolEntries)}*)

          def resources(): List[Mcp.Resource] =
            List(${Term.varargs[Mcp.Resource](resourceEntries)}*)

          def prompts(): List[Mcp.Prompt] = List(${Term.varargs[Mcp.Prompt](promptEntries)}*)

          def invokeTool(server: interface, client: Mcp.Client, method: Text, input: Json): Json =
            $toolInvocation(server)(method, input, client)

          def invokePrompt
            ( server: interface, client: Mcp.Client, method: Text, input: Map[Text, Text] )
          :   List[Discourse] =

            $promptInvocation(server)(method, input, client)

          def invokeResource(server: interface, method: Text): Mcp.Contents =
            $resourceInvocation(server)(method)
      }
