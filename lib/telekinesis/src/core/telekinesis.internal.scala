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
package telekinesis

import scala.caps
import scala.collection.immutable.Seq
import scala.quoted.{Expr, Quotes}

import anticipation.*
import contingency.*
import fulminate.*
import gigantism.*
import gossamer.*
import prepositional.*
import rudiments.*
import spectacular.*
import urticose.*
import vacuous.*
import zephyrine.*

object internal:
  def expand
    ( todo:   List[Term of Any],
      method: Optional[Term of Http.Method] = Unset,
      status: Optional[Term of Http.Status] = Unset,
      done:   List[Term of Http.Header]     = Nil )
    ( using Quotes )
  :   (Optional[Term of Http.Method], Optional[Term of Http.Status], Term of List[Http.Header]) =

    def unnamed[value: Lucid](value: Term of value, tail: List[Term of Any]) =
      val summoned = Term.summon[Directive of ? >: value].or:
        val typeName = Type[value].quoted.show
        halt(m"the type $typeName does not uniquely identify a particular HTTP header")

      summoned.absolve match
        case '{type keyType <: Label; $directive: (Directive { type Self = keyType })} =>
          Type[keyType].absolve match
            case Type.Constant(key: String) =>
              val header: Term of Http.Header =
                '{Http.Header(${Term(key)}.tt.uncamel.kebab, $directive.encode($value))}

              expand(tail, method, status, header :: done)

    todo match
      case '{$method2: Http.Method} :: tail =>
        if method.present then halt(m"the request method can only be specified once")
        expand(tail, method2.term, status, done)

      case '{("", $method2: Http.Method)} :: tail =>
        if method.present then halt(m"the request method can only be specified once")
        expand(tail, method2.term, status, done)

      case '{$status2: Http.Status} :: tail =>
        if status.present then halt(m"the HTTP status can only be specified once")
        expand(tail, method, status2.term, done)

      case '{("", $status2: Http.Status)} :: tail =>
        if status.present then halt(m"the HTTP status can only be specified once")
        expand(tail, method, status2.term, done)

      case '{("", $value: valueType)} :: tail =>
        unnamed[valueType](value, tail)

      case '{type keyType <: Label; ($key: keyType, $value: valueType)} :: tail =>
        val label: String = key.term.value.or(halt(m"the header name is not a literal"))
        val name: Text = label.tt.uncamel.map(_.capitalize).kebab

        val Directive = Term.summon[keyType is Directive of valueType].or:
          val typeName = Type[valueType].quoted.show
          halt(m"the header $name cannot take a value of type $typeName")

        val header: Term of Http.Header =
          '{Http.Header($key.tt.uncamel.kebab, $Directive.encode($value))}

        expand(tail, method, status, header :: done)

      case '{$value: valueType} :: tail =>
        unnamed[valueType](value, tail)

      case _ =>
        (method, status, Term.list(done.reverse))
  // The `Postable` evidence stays an `Expr`: its type has a capture set, which a `Term`'s
  // invariant `Topic` cannot carry.
  def submit[target: Lucid, payload: Lucid]
    ( submit:   Term of Http.Submit[target],
      headers:  Term of (Seq[(Label, Any)] | Seq[Any]),
      online:   Term of Online,
      loggable: Term of (Http.Event is Loggable),
      payload:  Term of payload,
      postable: Expr[(payload is Postable)^],
      client:   Term of (Http.Client onto target) )
    ( using Quotes )
  :   Term of Http.Response =

    headers.narrow[Seq[Any]].absolve match
      case Term.Varargs(terms) =>
        val (method0, _, headers) = expand(terms)
        val method: Term of Http.Method = method0.or('{Http.Post})

        ' {
            // No `Online` binding in the staged code: the permission gates summonability of
            // the enclosing extension method, and (with `Online` a capability) a local
            // capability-typed given inside the quote would trip the quote wall and, under
            // separation checking, hide the outer parameter from later statements.

            // Staging-boundary seal: quoted types must stay pure, so the (honestly
            // tracked) evidence is sealed on entry to the generated code. The
            // capability is fully applied within this request expression.
            given postable0: (payload is Postable) =
              // [quote-wall] staging-boundary seal of postable evidence
              caps.unsafe.unsafeAssumePure($postable)

            // Staging-boundary seal, like `postable0` below: quoted types must stay pure.
            given loggable0: Http.Event is Loggable =
              // [quote-wall] staging-boundary seal of loggable evidence
              caps.unsafe.unsafeAssumePure($loggable)

            val host: Host = $submit.host
            val path = $submit.originForm
            val contentType = Http.Header(t"content-type", postable0.mediaType($payload).show)

            val request =
              Http.Request
                ( $method,
                  1.1,
                  host,
                  path,
                  contentType :: $headers,
                  // Staging-boundary seal, as for `postable0`: the inliner sees through the
                  // sealed given to the evidence proxy, which the spring would retain.
                  // [quote-wall] staging-boundary seal of the request body's spring
                  caps.unsafe.unsafeAssumePure:
                    new Spring[Data]:
                      def apply()(using Tactic[Truncation.Error]): (Stream[Data] over Credit)^ =
                        postable0.stream($payload) )

            $client.request(request, $submit.target)
          }


  def fetch[target: Lucid]
    ( fetch:    Term of Http.Fetch[target],
      headers:  Term of Seq[Any],
      online:   Term of Online,
      loggable: Term of (Http.Event is Loggable),
      client:   Term of (Http.Client onto target) )
    ( using Quotes )
  :   Term of Http.Response =

    headers.absolve match
      case Term.Varargs(terms) =>
        val (method0, _, headers) = expand(terms)
        val method: Term of Http.Method = method0.or('{Http.Get})

        ' {
            // No `Online` binding, as in `submit` above.
            // Staging-boundary seal, like `postable0` below: quoted types must stay pure.
            given loggable0: Http.Event is Loggable =
              // [quote-wall] staging-boundary seal of loggable evidence
              caps.unsafe.unsafeAssumePure($loggable)

            val path = $fetch.originForm

            val request =
              Http.Request
                ( $method,
                  1.1,
                  $fetch.host,
                  path,
                  $headers,
                  new Spring[Data]:
                    def apply()(using Tactic[Truncation.Error]): (Stream[Data] over Credit)^ =
                      Http.emptyBody() )

            $client.request(request, $fetch.target)
          }


  def response(headers: Term of Seq[Any])(using Quotes)
  :   Term of (Http.Response.Protoresponse | Http.Response) =

    headers.absolve match
      case Term.Varargs(terms) =>
        val served: Optional[Term of (Http.Response.Protoresponse | Http.Response)] = terms match
          case '{$value: valueType} :: Nil =>
            Term.summon[(? >: valueType) is Servable].let: servable =>
              '{$servable.serve($value)}

          case _ =>
            Unset

        served.or:
          val (_, status, headers2) = expand(terms)
          val status2 = status.lay[Term of Optional[Http.Status]]('{Unset})(status => status)
          '{Http.Response.Protoresponse($status2, $headers2)}
