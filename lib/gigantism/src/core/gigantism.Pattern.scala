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

import dotty.tools.dotc.ast.{Trees, tpd, untpd}
import dotty.tools.dotc.core.{Contexts, Flags, Names, StdNames, Symbols}

import anticipation.*
import vacuous.*

// A pattern of a `case`, as a macro sees it: what a value is matched against. It is not a
// term — it has no value — though it is written with some of the same words, so its shapes are
// its own: a `Pattern.Typed` is `_: Text` where a `Term.Typed` is `value: Text`.
//
// No test tells a pattern from a term by its tree alone (`None` is both), so a pattern is known
// to be one by where it was found: in a `Term.Case`, or within another pattern.
@unexported
opaque type Pattern <: Tree = Tree

object Pattern extends scala.caps.Pure:
  private def wrap(tree: tpd.Tree): Pattern = Universal.cast[Pattern](tree)

  private def wildcard(tree: tpd.Tree): Boolean = tree match
    case ident: tpd.Ident => ident.name == StdNames.nme.WILDCARD
    case _                => false

  // The rest of a sequence is written `_*`, and is typed as that name, ascribed the type of
  // the sequence.
  private def sequence(tree: tpd.Tree): Boolean = tree match
    case ident: tpd.Ident => ident.name == StdNames.nme.WILDCARD_STAR
    case typed: tpd.Typed => sequence(typed.expr)
    case _                => false

  // What the gathered rest of a sequence is matched against, where a tree is one, and the
  // empty tree where it is not. Proscala's `-Zgatherable-patterns` writes `rest*` as an
  // extractor whose function is a closure it has made — which gathers the rest into the
  // collection a `Gatherable` names — applied to the one pattern the collection is matched
  // against, and ascribed a repeated type. No pattern written in source has a closure for its
  // extractor, so the shape is known by that alone.
  private def gathering(tree: tpd.Tree): tpd.Tree = tree match
    case typed: tpd.Typed => typed.expr match
      case extractor: tpd.UnApply => extractor.fun match
        case Trees.Select(Trees.Block(_, _: tpd.Closure), _) => extractor.patterns match
          case scala.::(inner, scala.Nil) => inner
          case _                          => tpd.EmptyTree

        case _ =>
          tpd.EmptyTree

      case _ =>
        tpd.EmptyTree

    case _ =>
      tpd.EmptyTree

  // The pattern which matches anything, `_`.
  opaque type Wildcard <: Pattern = Pattern

  object Wildcard:
    given test: TypeTest[Optional[Tree], Wildcard] = shapeTest(wildcard(_))

    def apply()(using Quotes): Wildcard =
      given Contexts.Context = context
      positioned(untpd.Ident(StdNames.nme.WILDCARD).withType(Symbols.defn.AnyType))

    def unapply(pattern: Wildcard): Boolean = true

  // The pattern which matches every remaining element of a sequence: the `_*` of `rest*`.
  opaque type Sequence <: Pattern = Pattern

  object Sequence:
    given test: TypeTest[Optional[Tree], Sequence] = shapeTest(sequence(_))
    def unapply(pattern: Sequence): Boolean = true

  // The rest of a sequence, gathered into a collection and matched against a pattern of its
  // own: what `rest*` is in source compiled with Proscala's `-Zgatherable-patterns`, where the
  // pattern is the name, `rest @ _`. Without that option `rest*` is a `Bind` of a `Sequence`.
  opaque type Gathered <: Pattern = Pattern

  object Gathered:
    given test: TypeTest[Optional[Tree], Gathered] = shapeTest(!gathering(_).isEmpty)
    def unapply(pattern: Gathered): Some[Pattern] = Some(pattern.pattern)

    extension (gathered: Gathered)
      def pattern: Pattern = wrap(gathering(gathered.rawTree))

  // A pattern which gives a name to what another pattern matches, `name @ pattern`; a name on
  // its own, `case name`, is one over a wildcard.
  opaque type Bind <: Pattern = Pattern

  object Bind:
    given test: TypeTest[Optional[Tree], Bind] = shapeTest(_.isInstanceOf[tpd.Bind])

    // A new name, for a value of the given type; the body of the case refers to it as
    // `bind.symbol.ref`.
    def apply(name: Text, tpe: Type, pattern: Pattern)(using Quotes): Bind =
      given Contexts.Context = context

      val symbol =
        Symbols.newSymbol(context.owner, Names.termName(name.s), Flags.Case, tpe.rawType)

      positioned(tpd.Bind(symbol, pattern.rawTree))

    def unapply(pattern: Bind)(using Quotes): (Symbol.Field, Pattern) =
      (pattern.symbol, pattern.pattern)

    extension (bind: Bind)
      def symbol(using Quotes): Symbol.Field =
        Universal.cast[Symbol.Field](wrapSymbol(bind.rawTree.symbol(using context)))

      def pattern: Pattern = wrap(Universal.cast[tpd.Bind](bind.rawTree).body)

  // A pattern which matches what another does, where it is also a value of a type:
  // `_: Text`, or an extractor whose argument's type the scrutinee is tested for.
  opaque type Typed <: Pattern = Pattern

  object Typed:
    given test: TypeTest[Optional[Tree], Typed] = shapeTest: tree =>
      tree.isInstanceOf[tpd.Typed] && !sequence(tree) && gathering(tree).isEmpty

    def apply(pattern: Pattern, tpe: Type)(using Quotes): Typed =
      given Contexts.Context = context
      positioned(tpd.Typed(pattern.rawTree, typeTree(tpe.rawType)))

    def unapply(pattern: Typed): (Pattern, Type) = (pattern.pattern, pattern.ascription)

    extension (typed: Typed)
      def pattern: Pattern = wrap(Universal.cast[tpd.Typed](typed.rawTree).expr)
      def ascription: Type = wrapType(Universal.cast[tpd.Typed](typed.rawTree).tpt.tpe)

  // A pattern which matches what any of several patterns does, `first | second`.
  opaque type Alternatives <: Pattern = Pattern

  object Alternatives:
    given test: TypeTest[Optional[Tree], Alternatives] = shapeTest(_.isInstanceOf[tpd.Alternative])

    def apply(patterns: Pattern*)(using Quotes): Alternatives =
      given Contexts.Context = context
      positioned(tpd.Alternative(lowered(patterns)(_.rawTree)))

    def unapplySeq(pattern: Alternatives): Some[List[Pattern]] = Some(pattern.patterns)

    extension (alternatives: Alternatives)
      def patterns: List[Pattern] =
        List.from(Universal.cast[tpd.Alternative](alternatives.rawTree).trees.map(wrap(_)))

  // A pattern which takes a value apart with an `unapply` method, `Some(value)`: the term for
  // the method, and a pattern for each part it yields. Matched with its patterns written out,
  // `Pattern.Extractor(function, pattern)`, or all together, `Pattern.Extractor(function,
  // patterns*)`. There is no constructor: a macro which wants one writes the `match` in a
  // quote.
  opaque type Extractor <: Pattern = Pattern

  object Extractor:
    given test: TypeTest[Optional[Tree], Extractor] = shapeTest(_.isInstanceOf[tpd.UnApply])

    def unapplySeq(pattern: Extractor): (Term, List[Pattern]) =
      ( pattern.function,
        List.from(Universal.cast[tpd.UnApply](pattern.rawTree).patterns.map(wrap(_))) )

    extension (extractor: Extractor)
      def function: Term = wrapTerm(Universal.cast[tpd.UnApply](extractor.rawTree).fun)

      def patterns: List[Pattern] =
        List.from(Universal.cast[tpd.UnApply](extractor.rawTree).patterns.map(wrap(_)))

      // The given instances which the `unapply` method was passed.
      def implicits: List[Term] =
        List.from(Universal.cast[tpd.UnApply](extractor.rawTree).implicits.map(wrapTerm(_)))

  // A pattern which matches a value equal to that of a term: a literal, `case 1`, or a stable
  // name, `case None`.
  opaque type Value <: Pattern = Pattern

  object Value:
    given test: TypeTest[Optional[Tree], Value] = shapeTest:
      case _: tpd.Literal    => true
      case tree: tpd.RefTree => tree.name.isTermName && !wildcard(tree) && !sequence(tree)
      case _                 => false

    // The term is a literal or a stable name; `Pattern.Value(Term(1))` is `case 1`.
    def apply(term: Term): Value = wrap(term.tree)
    def unapply(pattern: Value): Some[Term] = Some(pattern.term)

    extension (value: Value) def term: Term = wrapTerm(value.rawTree)
