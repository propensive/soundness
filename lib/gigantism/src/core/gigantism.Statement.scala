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
import dotty.tools.dotc.ast.tpd.changeNonLocalOwners
import dotty.tools.dotc.core.{Contexts, Flags, Names, Symbols}

import anticipation.*
import vacuous.*

// What a block is made of: a term, evaluated for its effect, or a definition. `Term` and
// `Definition` are its two subtypes, and a statement is matched as one or the other.
@unexported
opaque type Statement <: Tree = Tree

private[gigantism] def wrapStatement(tree: tpd.Tree): Statement = Universal.cast[Statement](tree)

extension (statement: Statement)
  private[gigantism] def statementTree: tpd.Tree = Universal.cast[tpd.Tree](statement)

// A statement which introduces a name: a `val`, a `def` or a class.
opaque type Definition <: Statement = Statement

object Definition extends scala.caps.Pure:
  // A definition which a macro makes is of a new name, local to the place the macro is expanded.
  // The stock API has a macro say which definition owns each one it makes, and move whatever
  // the body of a definition itself defines to the new owner (`changeOwner`); a mistake in
  // either is found only when the compiler checks the tree, if then. Neither is asked of a
  // macro here: a new name is owned by the definition the macro is expanded in, and the
  // definitions within a body become the new definition's own when the body is given.
  private def value(name: Text, tpe: Type, body: Term, flags: Flags.FlagSet)(using Quotes): Val =
    given Contexts.Context = context
    val symbol = Symbols.newSymbol(context.owner, Names.termName(name.s), flags, tpe.rawType)
    positioned(tpd.ValDef(symbol.asTerm, body.tree.changeNonLocalOwners(symbol)))

  given test: TypeTest[Optional[Tree], Definition] = shapeTest(_.isInstanceOf[tpd.MemberDef])

  extension (definition: Definition)
    def name: Text =
      scala.Universal.toString(Universal.cast[tpd.MemberDef](definition.statementTree).name).tt

  // The definition of a `val`, a `var` or a parameter.
  opaque type Val <: Definition = Definition

  object Val:
    given test: TypeTest[Optional[Tree], Val] = shapeTest(_.isInstanceOf[tpd.ValDef])

    // The definition of a new local `val`, of a name, a type and a value; the terms which
    // follow it refer to it as `definition.ref`.
    def apply(name: Text, tpe: Type, body: Term)(using Quotes): Val =
      value(name, tpe, body, Flags.EmptyFlags)

    def unapply(definition: Val)(using Quotes): (Symbol.Field, Optional[Term]) =
      (definition.symbol, definition.body)

    extension (definition: Val)
      def symbol(using Quotes): Symbol.Field =
        Universal.cast[Symbol.Field](wrapSymbol(definition.statementTree.symbol(using context)))

      // The term which refers to what is defined, where it is in scope.
      def ref(using Quotes): Term = definition.symbol.ref

      // What the name is defined as, which a parameter or an abstract member does not have.
      def body(using Quotes): Optional[Term] =
        given Contexts.Context = context
        val rhs = Universal.cast[tpd.ValDef](definition.statementTree).rhs
        if rhs.isEmpty then Unset else wrapTerm(rhs)

  // The definition of a new local `var`: a `Definition.Val` whose name may be given another
  // value, with `Term.Assign(definition.ref, value)`.
  object Var:
    def apply(name: Text, tpe: Type, body: Term)(using Quotes): Val =
      value(name, tpe, body, Flags.Mutable)

  // The definition of a new local `given`: a `Definition.Val` which a search for a given
  // instance finds in the terms which follow it, and in the bodies of the others defined
  // beside it, since its value is not made until it is first wanted.
  object Given:
    def apply(name: Text, tpe: Type, body: Term)(using Quotes): Val =
      value(name, tpe, body, Flags.Given | Flags.Lazy)

  // The definition of a method.
  opaque type Method <: Definition = Definition

  object Method:
    given test: TypeTest[Optional[Tree], Method] = shapeTest(_.isInstanceOf[tpd.DefDef])

    // The definition of a new local method of one clause of parameters, each a name and a
    // type, whose body is made from the terms which refer to them. The terms which follow it
    // call it as `Term.Apply(definition.ref, arguments*)`.
    def apply(name: Text, parameters: List[(Text, Type)], result: Type)(body: List[Term] => Term)
      ( using Quotes )
    :   Method =

      apply(Symbol.Method.local(name, parameters, result))(body)

    // The definition of a method which was declared beforehand, with `Symbol.Method.local`, so
    // that the bodies of several could refer to each other.
    def apply(symbol: Symbol.Method)(body: List[Term] => Term)(using Quotes): Method =
      given Contexts.Context = context

      positioned:
        tpd.DefDef
          ( symbol.raw.asTerm,
            parameters =>
              body(Universal.cast[List[Term]](List.from(parameters.flatten))).tree
              . changeNonLocalOwners(symbol.raw) )

    def unapply(definition: Method)(using Quotes): (Symbol.Method, Optional[Term]) =
      (definition.symbol, definition.body)

    extension (definition: Method)
      def symbol(using Quotes): Symbol.Method =
        Universal.cast[Symbol.Method](wrapSymbol(definition.statementTree.symbol(using context)))

      // The term which refers to the method, to be applied to its arguments.
      def ref(using Quotes): Term = definition.symbol.ref

      // What the method is defined as, which an abstract method does not have.
      def body(using Quotes): Optional[Term] =
        given Contexts.Context = context
        val rhs = Universal.cast[tpd.DefDef](definition.statementTree).rhs
        if rhs.isEmpty then Unset else wrapTerm(rhs)
