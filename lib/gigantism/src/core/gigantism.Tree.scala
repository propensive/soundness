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

import vacuous.*

// Any part of a program which is written, as a macro sees it: a statement — a term or a
// definition — a pattern, or a case of a `match`. A term is made of them, as a tree is of its
// branches, so they are what a search of a term finds, and each is matched as the shape it has:
// `term.sweep { case Term.Literal(text: String) => text }`.
@unexported
opaque type Tree <: scala.caps.Pure = AnyRef & scala.caps.Pure

private[gigantism] def wrapTree(tree: tpd.Tree): Tree = Universal.cast[Tree](tree)

extension (tree: Tree)
  private[gigantism] def rawTree: tpd.Tree = Universal.cast[tpd.Tree](tree)

// The test which guards a shape's extractor: every shape is erased to the same class, so that a
// part of a program has one is checked by a predicate on the compiler's tree.
//
// A shape is tested of a tree which may be absent, so that what an operation finds is matched
// as it is — `definition.body match case Term.Apply(function, _*) => …` — and an absent tree
// has no shape. (`Unset` is `null` beneath its opaque type, which is how it is told apart
// here.) A test of an `Optional[Tree]` is, by contravariance, a test of a `Tree`, a
// `Statement`, a `Term` or a `Pattern`.
private[gigantism] def shapeTest[shape <: Tree](predicate: tpd.Tree -> Boolean)
:   TypeTest[Optional[Tree], shape] =

  new TypeTest[Optional[Tree], shape]:
    def unapply(tree: Optional[Tree]): Option[tree.type & shape] =
      val raw = Universal.cast[tpd.Tree | Null](tree)
      if raw == null || !predicate(raw) then None else Some(Universal.cast[tree.type & shape](tree))

// The operations which every kind of `Tree` has, for looking through what it is made of. They
// are found for a `Term`, a `Pattern` or a `Term.Case` here, in the companion of the type each
// is a subtype of.
//
// These stand for the stock `TreeAccumulator`, `TreeTraverser` and `TreeMap`, which are classes
// to be extended, with an owner to be passed down by hand. A macro which searches a tree wants
// one of three things: everything of some shape in it, a running result, or the same tree with
// some terms replaced.
object Tree extends scala.caps.Pure:
  extension (tree: Tree)
    // The parts this one is directly made of, in the order they are written.
    def children(using Quotes): List[Tree] =
      given Contexts.Context = context

      val gather = new tpd.TreeAccumulator[scala.List[tpd.Tree]]:
        def apply(found: scala.List[tpd.Tree], node: tpd.Tree)(using Contexts.Context)
        :   scala.List[tpd.Tree] =

          if node.isEmpty then found else node :: found

      Universal.cast[List[Tree]](List.from(gather.foldOver(scala.Nil, tree.rawTree).reverse))

    // A result computed from this and every part within it, at any depth, each before the
    // parts it is made of, in the order they are written.
    def fold[state](initial: state)(lambda: (state, Tree) => state)(using Quotes): state =
      val accumulator = new tpd.TreeAccumulator[state]:
        def apply(value: state, node: tpd.Tree)(using Contexts.Context): state =
          if node.isEmpty then value else foldOver(lambda(value, wrapTree(node)), node)

      accumulator(initial, tree.rawTree)(using context)

    // What a partial function makes of each part it is defined for, among this and every part
    // within it, in the same order: the name is the one a collection has for the same.
    def sweep[result](lambda: PartialFunction[Tree, result])(using Quotes): List[result] =
      val found = tree.fold[scala.List[result]](scala.Nil): (found, next) =>
        if lambda.isDefinedAt(next) then lambda(next) :: found else found

      List.from(found.reverse)

  extension [tree <: Tree](subject: tree)
    // The same, with each term a partial function is defined for replaced by what it makes of
    // it. A term which is replaced is not looked into, nor is its replacement.
    def rewrite(lambda: PartialFunction[Term, Term])(using Quotes): tree =
      val map = new tpd.TreeMap:
        override def transform(node: tpd.Tree)(using Contexts.Context): tpd.Tree =
          if node.isTerm && lambda.isDefinedAt(wrapTerm(node)) then lambda(wrapTerm(node)).tree
          else super.transform(node)

      Universal.cast[tree](map.transform(subject.rawTree)(using context))
