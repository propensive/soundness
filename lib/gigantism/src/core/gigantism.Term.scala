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
package gigantism

import scala.quoted.runtime.impl.{ExprImpl, QuotesImpl, SpliceScope}
import scala.quoted.{Expr, Quotes}
import scala.reflect.TypeTest

import dotty.tools.dotc.ast.tpd
import dotty.tools.dotc.core.Contexts

import anticipation.*
import prepositional.*

// A term of a program, as a macro sees it. One type stands for what `scala.quoted` splits into
// `Expr[topic]` and `quotes.reflect.Term`: the two aspects are independent refinements, so a
// `Term of Int` is a term whose static type is `Int`, a `Term in Apply` is one whose syntactic
// shape is an application, and a `Term of Int in Apply` is both. A bare `Term` is known to be
// neither: its shape is unknown, and it need not be a value at all (the `fun` of an `Apply` is
// a method reference), which is why only a `Term of topic` converts to an `Expr[topic]`.
//
// The representation is the compiler's own tree, so no value of this type is path-dependent on
// a `Quotes`; operations which need the compiler's context take a `Quotes` as usual.
// It is `caps.Pure`, an erased marker, since a tree holds no capability: without it, a `Term`
// bound to a name is a tracked capability to the capture checker.
into opaque type Term <: scala.caps.Pure & { type Topic; type Form } =
  tpd.Tree & scala.caps.Pure & { type Topic; type Form }

// The parameter type of a shape's extractor. The compiler consults a `TypeTest` only for a
// reference to an abstract or opaque type, never for a refinement such as `Term in Apply`, so an
// extractor which took the refinement would match every term unchecked.
opaque type Shaped[form] <: Term in form = Term in form

object Term extends scala.caps.Pure:
  given termIsExpr: [topic] => Quotes => Conversion[Term of topic, Expr[topic]] = _.expr
  given exprIsTerm: [topic] => Conversion[Expr[topic], Term of topic] = _.term

  extension [topic](term: Term of topic)
    def expr(using Quotes): Expr[topic] =
      ExprImpl(term.tree, SpliceScope.getCurrent(using context)).asInstanceOf[Expr[topic]]

  extension (term: Term)
    def show(using Quotes): Text = term.tree.show(using context).tt
    def tpe(using Quotes): Type = wrapType(term.tree.tpe)

  // The term beneath the `Inlined` wrappers which the argument of an inline method arrives in,
  // and the term itself where there are none; a macro applies it to any term whose shape it is
  // about to match on. What is known of the term's static type is kept; its shape is not.
  extension [topic](term: Term of topic)
    def uninlined: Term of topic = term.tree match
      case tpd.Inlined(_, Nil, expansion) =>
        wrapTerm(expansion).asInstanceOf[Term of topic].uninlined

      case _ =>
        term

private[gigantism] def context(using quotes: Quotes): Contexts.Context =
  quotes.asInstanceOf[QuotesImpl].ctx

// The bridge between a term and the compiler's tree, for the shapes defined in other files,
// where `Term` is opaque.
private[gigantism] def wrapTerm(tree: tpd.Tree): Term = tree.asInstanceOf[Term]
extension (term: Term) private[gigantism] def tree: tpd.Tree = term

private[gigantism] def shapeTest[scrutinee <: Term, form](predicate: tpd.Tree -> Boolean)
:   TypeTest[scrutinee, Shaped[form]] =

  new TypeTest[scrutinee, Shaped[form]]:
    def unapply(term: scrutinee): Option[term.type & Shaped[form]] =
      if predicate(term) then Some(term.asInstanceOf[term.type & Shaped[form]]) else None

extension [topic](expr: Expr[topic])
  def term: Term of topic = expr.asInstanceOf[ExprImpl].tree.asInstanceOf[Term of topic]
