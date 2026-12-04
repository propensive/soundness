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

import scala.quoted.Quotes
import scala.reflect.TypeTest

import dotty.tools.dotc.ast.tpd
import dotty.tools.dotc.core.Contexts

import anticipation.*
import vacuous.*

// What a block is made of: a term, evaluated for its effect, or a definition. `Term` and
// `Definition` are its two subtypes, and a statement is matched as one or the other.
opaque type Statement <: scala.caps.Pure = AnyRef & scala.caps.Pure

private[gigantism] def wrapStatement(tree: tpd.Tree): Statement = tree.asInstanceOf[Statement]

extension (statement: Statement)
  private[gigantism] def statementTree: tpd.Tree = statement.asInstanceOf[tpd.Tree]

// The test which guards a shape's extractor: every shape is erased to the same class, so that a
// statement has one is checked by a predicate on the tree.
private[gigantism] def shapeTest[shape <: Statement](predicate: tpd.Tree -> Boolean)
:   TypeTest[Statement, shape] =

  new TypeTest[Statement, shape]:
    def unapply(statement: Statement): Option[statement.type & shape] =
      if predicate(statement.statementTree)
      then Some(statement.asInstanceOf[statement.type & shape])
      else None

// A statement which introduces a name: a `val`, a `def` or a class.
opaque type Definition <: Statement = Statement

object Definition extends scala.caps.Pure:
  given test: TypeTest[Statement, Definition] = shapeTest(_.isInstanceOf[tpd.MemberDef])

  extension (definition: Definition)
    def name: Text = definition.statementTree.asInstanceOf[tpd.MemberDef].name.toString.tt

  // The definition of a `val`, a `var` or a parameter.
  opaque type Val <: Definition = Definition

  object Val:
    given test: TypeTest[Statement, Val] = shapeTest(_.isInstanceOf[tpd.ValDef])

    def unapply(definition: Val)(using Quotes): (Symbol.Field, Optional[Term]) =
      (definition.symbol, definition.body)

    extension (definition: Val)
      def symbol(using Quotes): Symbol.Field =
        wrapSymbol(definition.statementTree.symbol(using context)).asInstanceOf[Symbol.Field]

      // What the name is defined as, which a parameter or an abstract member does not have.
      def body(using Quotes): Optional[Term] =
        given Contexts.Context = context
        val rhs = definition.statementTree.asInstanceOf[tpd.ValDef].rhs
        if rhs.isEmpty then Unset else wrapTerm(rhs)
