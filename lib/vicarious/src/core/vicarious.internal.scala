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
package vicarious

import scala.collection.immutable.{List, Nil}
import scala.compiletime.*
import scala.quoted.{Expr, Quotes}

import anticipation.*
import denominative.*
import fulminate.*
import gigantism.*
import prepositional.*
import rudiments.*
import vacuous.*

object internal:
  // The fields of a case class, in the order of its parameters; any other type has none.
  private def caseFields(tpe: Type)(using Quotes): proscenium.List[Symbol.Field] =
    tpe.classSymbol.lay(proscenium.List[Symbol.Field]())(_.fields)

  def catalog[key: Lucid, value: Lucid]
    ( lambda:   Term of ([field] => (field: field) -> value),
      value:    Term of key,
      classTag: Term of ClassTag[value] )
    ( using Quotes )
  :   Term of Catalog[key, value] =

    def fields(tpe: Type, term: Term): proscenium.List[Term of value] =
      caseFields(tpe).bind: field =>
        val member = term.select(field)

        member.tpe.widen.absolve match
          case '[field] =>
            val value: Term of value = '{$lambda[field](${member.narrow[field]})}
            value :: fields(Type[field], member)

    // The root value (`$lambda[key]($value)`) is prepended so the values align with the
    // root-inclusive `paths`/`fieldTypes` scheme: index 0 is the root, then each field depth-first.
    val root: Term of value = '{$lambda[key]($value)}
    val values = root :: fields(Type[key], value)

    ' {
        given classTag0: ClassTag[value] = $classTag
        Catalog(Array(${Term.varargs(values)}*))
      }


  private def fieldNames(tpe: Type, prefix: String)(using Quotes): List[String] =
    caseFields(tpe).fold[List[String]](Nil): (names, field) =>
      val label = if prefix == "" then field.name.s else prefix+"."+field.name.s
      names ::: (label :: fieldNames(field.info, label))

  // All flattened paths of `product`, depth-first, with the empty root path "" at index 0. A
  // `Proxy`'s `id` indexes into this list, so navigation from the root (`id` 0, path "") resolves
  // each field correctly — distinguishing the root from the first field (which both collided at 0).
  def paths[product: Lucid](using Quotes): List[String] = "" :: fieldNames(Type[product], "")

  // The flattened field types, aligned with `paths`: index 0 is the whole `product`, then each
  // field's type depth-first, matching the order `fieldNames` flattens labels.
  def fieldTypes[product: Lucid](using Quotes): List[Type] =
    def recur(tpe: Type): List[Type] =
      caseFields(tpe).fold[List[Type]](Nil): (types, field) =>
        types ::: (field.info :: recur(field.info))

    Type[product] :: recur(Type[product])


  def dereference[key: Lucid, value: Lucid, id <: Nat: Lucid](key: Term of String)(using Quotes)
  :   Term of (value | Proxy[key, value, Nat]) =

    val index = Type[id].absolve match
      case Type.Constant(index: Int) => index

    val all = paths[key]
    val prefix = all(index)
    val name = key.value.or(halt(m"the name of the field is not a literal"))
    val label = if prefix == "" then name else prefix+"."+name
    val target = all.indexOf(label)

    if target < 0 then halt(m"${label.tt} is not a valid field path")

    Type.Constant(target).absolve match
      case '[type id <: Nat; id] => '{Proxy[key, value, id](${Term(target)})}


  // Builds a `key is Specific over transport` from a partial function of field-path cases. Reads
  // each `case root.a.b() => instance` from the lambda's tree: the proxy in the pattern carries the
  // path's flattened index in its type, giving the dotted path and the field type to check the
  // instance (`transport { type Self = fieldType }`) against. The instances are paired with their
  // paths into the runtime `instances` map; the partial function itself is never run.
  //
  // The lambda stays an `Expr`: its type is a context function's, which captures, and so
  // cannot be the `Topic` of a `Term`.
  def specific[key: Lucid, transport: Lucid]
    ( lambda: Expr[(Proxy[key, Any, 0] aka "root") ?=> Specific.Cases[key]] )
    ( using Quotes )
  :   Term of (key is Specific over transport) =

    val all = paths[key]
    val types = fieldTypes[key]

    // Collect every `case` of the partial function, wherever the literal's desugaring placed it.
    val clauses: proscenium.List[Term.Case] =
      lambda.term.sweep { case clause: Term.Case => clause }

    // The proxy whose `unapply` drives a pattern — drilling through the `unapply` selection to
    // its qualifier (`root.hero.name`), whose type carries the path index.
    def proxyOf(tree: Tree): Term = tree.absolve match
      case Pattern.Extractor(function, _*) => proxyOf(function)
      case Term.Select(qualifier, _)       => qualifier
      case Term.Apply(function, _*)        => proxyOf(function)
      case Term.TypeApply(function, _*)    => proxyOf(function)
      case Term.Inlined(_, body)           => proxyOf(body)

    val indexed: proscenium.List[(Int, Term of Any)] = clauses.map: clause =>
      val index = proxyOf(clause.pattern).tpe.widen.dealias.absolve match
        case Type.Applied(_, _, _, Type.Constant(index: Int)) => index

      val required = Type.Refinement(Type[transport], "Self".tt, types(index))
      val body = clause.body

      if !(body.tpe.widen <:< required)
      then halt(m"the instance for this path is not a ${required.show}", body.position)

      (index, body.narrow[Any])

    val pairs: proscenium.List[Term of (String, Any)] = indexed.map: (index, instance) =>
      val pair: Term of (String, Any) = '{(${Term(all(index))}, $instance)}
      pair

    val keys: proscenium.List[Term of String] = indexed.map { (index, _) => Term(all(index)) }

    ' {
        new Specific:
          type Self = key
          type Transport = transport
          def instances: Map[String, Any] = Map(${Term.varargs[(String, Any)](pairs)}*)
          def paths: proscenium.List[String] = proscenium.List(${Term.varargs[String](keys)}*)
      }

    . term.narrow[key is Specific over transport]


  def proxy[key: Lucid, value: Lucid](using Quotes): Term of Proxy[key, value, 0] =
    val fields = paths[key]

    def recur(prefix: String, tpe: Type): Type =
      val index: Int = fields.indexOf(prefix)
      val base: Type = Type.Applied(Type[Proxy], Type[key], Type[value], Type.Constant(index))

      caseFields(tpe).fold(base): (state, next) =>
        val label = if prefix == "" then next.name.s else prefix+"."+next.name.s
        Type.Refinement.value(state, next.name, recur(label, next.info))

    recur("", Type[key]).absolve match
      case '[type proxyType <: Proxy[key, value, 0]; proxyType] =>
        '{Proxy[key, value, 0](0).asInstanceOf[proxyType]}
