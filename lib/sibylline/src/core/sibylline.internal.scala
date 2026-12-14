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

import scala.quoted.Quotes

import anticipation.*
import contingency.*
import denominative.*
import fulminate.*
import gigantism.*
import gossamer.*
import jacinta.*
import prepositional.*
import rudiments.*
import symbolism.*
import vacuous.*
import murmuration.to

object internal:
  // An argument decoded where a tool is invoked, or `Unset` if it is malformed. A method,
  // rather than a `safely` written in the quote below: the closure `safely` takes would
  // be read from TASTy at each expansion, with parameter types declared rather than
  // inferred, and its `CanThrow` parameter could not take the capture set expected of it.
  def argument[param](json: Json)(using param is Json.Decodable): Optional[param] =
    safely(json.as[param])

  def toolkit[tools: Lucid](target: Term of tools): Macro[Toolkit] =
    // A method's annotations, and those of the methods it overrides.
    def annotations(method: Symbol.Method): List[Term] =
      method.annotations + method.overridden.bind(_.annotations)

    val owner = Type[tools].classSymbol.or(halt(m"the target's type is not a class"))

    val methods = owner.ownMethods.filter: method =>
      annotations(method).exists(_.tpe <:< Type[ability])

    if methods.nil then halt(m"no @ability-annotated methods were found on the target")

    def explicit(method: Symbol.Method): List[Symbol.Field] = method.parameters match
      case clause :: _ => clause
      case _           => Nil

    // The wire specifications: one `Llm.Tool` per method, its parameters' schemas summoned as
    // `Schematic over JsonSchema` instances.
    val entries: List[Term of Llm.Tool] = methods.map: method =>
      val about: Optional[Term of synesthesia.about] =
        annotations(method).seek(_.tpe <:< Type[synesthesia.about]).let(_.narrow[synesthesia.about])

      val description: Term of Text = about.lay[Term of Text]('{t""}) { about => '{$about.text} }

      val paramNames: List[Term of Text] = explicit(method).map: param =>
        '{${Term(param.name.s)}.tt}

      val params: List[Term of (Text, JsonSchema)] = explicit(method).map: param =>
        param.info.absolve match
          case '[param] =>
            val schematic = Term.summon[param is Schematic over JsonSchema].or:
              halt:
                m"there was no JSON schema for the parameter ${param.name} of ${method.name}"

            '{(${Term(param.name.s)}.tt, $schematic.schema())}

      ' {
          val required: List[Text] = ${Term.list(paramNames)}

          Llm.Tool
            ( ${Term(method.name.s)}.tt,
              $description,
              JsonSchema.Object
                ( properties = ${Term.list(params)}.to[Map],
                  required   = required ) )
        }

    // The dispatcher: a test of the tool's name against each method's, decoding each argument
    // from the model's JSON (a missing or malformed argument raises `Invalid`, which the tool
    // loop reports back to the model as an `is_error` result), applying the method, and encoding
    // its return value. A second, contextual parameter block is summoned here, at the expansion
    // site.
    def dispatch
      ( name:    Term of Text,
        request: Term of Map[Text, Json],
        tactic:  Term of (? <: Tactic[Llm.Error]^) )
    :   Macro[Json] =

      def invoke(method: Symbol.Method): Term of Json =
        val params: List[Term] = explicit(method).map: param =>
          param.info.absolve match
            case '[param] =>
              val decodable = Term.summon[param is Json.Decodable].or:
                halt:
                  m"""
                    could not find a contextual `${Type[param].show} is Decodable in Json`
                    instance for the parameter ${param.name} of ${method.name}
                  """

              ' {
                  given paramDecodable: (param is Json.Decodable) = $decodable

                  val value: param =
                    $request.at(${Term(param.name.s)}.tt)
                    . let: json => internal.argument[param](json)
                    . or:
                        abort
                          ( Llm.Error
                              ( Llm.Error.Reason.Invalid,
                                t"the argument ${${Term(param.name.s)}.tt} was malformed" ) )
                          ( using $tactic )

                  value
                }

        def contextual(clause: List[Symbol.Field]): List[Term] = clause.map: param =>
          param.info.absolve match
            case '[param] =>
              Term.summon[param].or:
                halt:
                  m"""
                    could not summon the contextual parameter ${param.name} of ${method.name}
                    at the Toolkit construction site
                  """

        val application: Term = method.parameters match
          case first :: second :: third :: _ =>
            halt:
              m"""
                tool definitions should have exactly one explicit parameter block and optionally
                one contextual parameter block
              """

          case _ :: second :: _ =>
            Term.Apply(Term.Apply(target.select(method), params*), contextual(second)*)

          case _ :: _ =>
            Term.Apply(target.select(method), params*)

          case _ =>
            target.select(method)

        method.result.absolve match
          case '[result] =>
            val encoder = Term.summon[result is Encodable in Json].or:
              halt:
                m"""
                  could not find a contextual `${Type[result].show} is Encodable in Json`
                  instance for the return type of ${method.name}
                """

            '{$encoder.encode(${application.narrow[result]})}

      def recur(methods: List[Symbol.Method]): Term of Json = methods match
        case method :: more =>
          '{if $name.s == ${Term(method.name.s)} then ${invoke(method)} else ${recur(more)}}

        case _ =>
          ' {
              abort(Llm.Error(Llm.Error.Reason.Invalid, t"the tool ${$name} is not defined"))
                ( using $tactic )
            }

      recur(methods)

    ' {
        new Toolkit:
          def specs: List[Llm.Tool] = ${Term.list(entries)}

          def invoke(name: Text, arguments: Json): Json raises Llm.Error =
            val tactic: Tactic[Llm.Error] = summon[Tactic[Llm.Error]]
            val request: Map[Text, Json] = safely(arguments.as[Map[Text, Json]]).or(Map())
            ${dispatch('name, 'request, 'tactic)}
      }
