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

import scala.quoted.{Expr, FromExpr, Quotes}

import dotty.tools.dotc.ast.tpd
import dotty.tools.dotc.core.{Contexts, Symbols, Types}
import dotty.tools.dotc.core.NameOps.stripModuleClassSuffix

import anticipation.*
import murmuration.*
import prepositional.*
import vacuous.*

// A type is spliceable where a term of it, which a macro is given, can be read as the value it
// would be: one which is a constant, or is built only of constants. `term.value` reads it, and
// is unset for a term which is anything else. An instance for a collection reads the
// collection's own literal — `List(1, 2, 3)`, as it is written or as a `Quotable` instance
// writes it — and the value of each of its elements.
//
// The instances for the types of Proscenium and Anticipation are here, and not with those
// types, which are defined beneath this library.
trait Spliceable extends scala.caps.Pure:
  type Self
  def splice(term: Term of Self)(using Quotes): Optional[Self]

object Spliceable:
  // An instance made from what reads a term as a value.
  private[gigantism] def apply[value](lambda: (Term of value, Quotes) -> Optional[value])
  :   value is Spliceable =

    new Spliceable:
      type Self = value
      def splice(term: Term of value)(using quotes: Quotes): Optional[value] = lambda(term, quotes)

  // An instance which the compiler's own unlifting provides, for a type of the standard
  // library.
  private def stock[value](using extract: FromExpr[value]): value is Spliceable = new Spliceable:
    type Self = value

    def splice(term: Term of value)(using Quotes): Optional[value] =
      extract.unapply(term.expr) match
        case Some(value) => value
        case None        => Unset

  // Each is for the type and for its subtypes, which are the types of its literals.
  given boolean: [value <: Boolean] => value is Spliceable = stock
  given byte: [value <: Byte] => value is Spliceable = stock
  given short: [value <: Short] => value is Spliceable = stock
  given int: [value <: Int] => value is Spliceable = stock
  given long: [value <: Long] => value is Spliceable = stock
  given float: [value <: Float] => value is Spliceable = stock
  given double: [value <: Double] => value is Spliceable = stock
  given char: [value <: Char] => value is Spliceable = stock
  given string: [value <: String] => value is Spliceable = stock

  given stringContext: StringContext is Spliceable = stock

  // An instance for a type which takes others reads the tree, and asks nothing of those
  // types but their own instances: a value is read without its type being known as a value,
  // where one cannot be written without it.
  //
  // An option is `Some(value)`, `new Some(value)`, `None` or `Option.empty`.
  given option: [value: Spliceable as spliceable] => Option[value] is Spliceable =
    new Spliceable:
      type Self = Option[value]

      def splice(term: Term of Option[value])(using Quotes): Optional[Option[value]] =
        given Contexts.Context = context
        val tree = bare(term.tree)
        val none = Symbols.defn.NoneModule.moduleClass

        def some(function: tpd.Tree): Boolean = unapplied(function) match
          case tpd.Select(tpd.New(tpt), _) => tpt.tpe.classSymbol == Symbols.defn.SomeClass
          case function                    => member(function, "scala.Some$", "apply")

        tree match
          case tpd.Apply(function, scala.List(operand)) if some(function) =>
            present(spliceable.splice(Universal.cast[Term of value](wrapTerm(operand))))(Some(_))

          case _ =>
            if tree.isInstanceOf[tpd.RefTree] && tree.tpe.widen.classSymbol == none then None
            else if member(unapplied(tree), "scala.Option$", "empty") then None
            else Unset

  // A text is a string where it is not opaque, so a string which is a constant is one; and it
  // is one where it is made from such a string, by `Text(string)` or by `string.tt`, as a
  // `Quotable` instance writes it.
  given text: Text is Spliceable = new Spliceable:
    type Self = Text

    def splice(term: Term of Text)(using Quotes): Optional[Text] =
      given Contexts.Context = context

      def made(symbol: Symbols.Symbol): Boolean =
        val name = symbol.name.mangledString
        val owner = symbol.owner.fullName.mangledString

        name == "apply" && owner == "anticipation.internal$.Text$"
        || name == "tt" && owner.startsWith("anticipation.")

      val source: tpd.Tree = bare(term.tree) match
        case tpd.Apply(function, scala.List(operand))
        if function.symbol.exists && made(function.symbol)
           && operand.tpe.widenTermRefExpr <:< Symbols.defn.StringType =>
          operand

        case tree =>
          tree

      present(string[String].splice(Universal.cast[Term of String](wrapTerm(source))))(_.tt)

  // A pair is `(left, right)`, `Tuple2(left, right)`, `new Tuple2(left, right)` or
  // `left -> right`.
  given pair: [left: Spliceable as leftSpliceable, right: Spliceable as rightSpliceable]
  =>  (left, right) is Spliceable =
    new Spliceable:
      type Self = (left, right)

      def splice(term: Term of (left, right))(using Quotes): Optional[(left, right)] =
        given Contexts.Context = context

        def tuple(function: tpd.Tree): Boolean = unapplied(function) match
          case tpd.Select(tpd.New(tpt), _) => tpt.tpe.classSymbol.fullName.mangledString == "scala.Tuple2"
          case function                    => member(function, "scala.Tuple2$", "apply")

        // The receiver of the standard library's `->`, which is `ArrowAssoc(left)`.
        def arrow(function: tpd.Tree): Optional[tpd.Tree] = unapplied(function) match
          case tpd.Select(receiver, name) if name.mangledString == "$minus$greater" =>
            bare(receiver) match
              case tpd.Apply(wrapper, scala.List(operand))
              if unapplied(wrapper).symbol.name.mangledString == "ArrowAssoc" =>
                operand

              case _ =>
                Unset

          case _ =>
            Unset

        def read(left: tpd.Tree, right: tpd.Tree): Optional[(left, right)] =
          leftSpliceable.splice(Universal.cast[Term of left](wrapTerm(left))) match
            case Unset => Unset

            case first =>
              present(rightSpliceable.splice(Universal.cast[Term of right](wrapTerm(right)))):
                second => (Universal.cast[left](first), second)

        bare(term.tree) match
          case tpd.Apply(function, scala.List(left, right)) if tuple(function) =>
            read(left, right)

          case tpd.Apply(function, scala.List(right)) =>
            arrow(function) match
              case Unset => Unset
              case left  => read(Universal.cast[tpd.Tree](left), right)

          case _ =>
            Unset

  given list: [element: Spliceable] => List[element] is Spliceable = new Spliceable:
    type Self = List[element]

    def splice(term: Term of List[element])(using Quotes): Optional[List[element]] =
      elements[element](term, "proscenium.List")

  given sequence: [element: Spliceable] => Sequence[element] is Spliceable = new Spliceable:
    type Self = Sequence[element]

    def splice(term: Term of Sequence[element])(using Quotes): Optional[Sequence[element]] =
      present(elements[element](term, "proscenium.Sequence")): list =>
        Sequence.from(List.iterator(list))

  // There is none for a `Chain`: to read one eagerly would misrepresent its lazy shape.

  given set: [element: {Spliceable, Discernible}] => Set[element] is Spliceable = new Spliceable:
    type Self = Set[element]

    def splice(term: Term of Set[element])(using Quotes): Optional[Set[element]] =
      present(elements[element](term, "proscenium.Set"))(list => Set.from(List.iterator(list)))

  given map: [key: {Spliceable, Discernible}, value: Spliceable]
  =>  ((key, value) is Spliceable)
  =>  Map[key, value] is Spliceable =
    new Spliceable:
      type Self = Map[key, value]

      def splice(term: Term of Map[key, value])(using Quotes): Optional[Map[key, value]] =
        present(elements[(key, value)](term, "proscenium.Map")): list =>
          Map.from(List.iterator(list))

  given ledger: [key: {Spliceable, Discernible}, value: Spliceable]
  =>  ((key, value) is Spliceable)
  =>  Ledger[key, value] is Spliceable =
    new Spliceable:
      type Self = Ledger[key, value]

      def splice(term: Term of Ledger[key, value])(using Quotes): Optional[Ledger[key, value]] =
        present(elements[(key, value)](term, "proscenium.Ledger")): list =>
          Ledger.from(List.iterator(list))

  // The values of the elements of a collection's literal: of a term which applies the `apply`
  // of the collection's companion to them, whether written out one by one or as a repeated
  // argument, or which is its `empty`, or `Nil`. It is unset if the term is anything else, or
  // if any element is not a value.
  private def elements[element](term: Term, companion: String)
    ( using spliceable: element is Spliceable, quotes: Quotes )
  :   Optional[List[element]] =

    given Contexts.Context = context
    val module = Symbols.requiredModule(companion).moduleClass

    // `Nil`, which is a list alone.
    val empty: Symbols.Symbol =
      if companion != "proscenium.List" then Symbols.NoSymbol
      else Symbols.requiredPackage("proscenium").requiredValue("Nil")

    // Whether a reference is to `Nil`, or to a definition which stands for it, as the one a
    // library exports does.
    def vacant(tpe: Types.Type): Boolean = tpe match
      case reference: Types.TermRef =>
        empty.exists && (reference.symbol == empty || vacant(reference.underlying))

      case method: Types.ExprType => vacant(method.resType)
      case _                      => false

    def member(tree: tpd.Tree, name: String): Boolean =
      tree.symbol.exists && tree.symbol.owner == module && tree.symbol.name.mangledString == name

    // A repeated argument is the elements beneath its ascription, and beneath the wrapper
    // which a splice leaves around what it splices.
    def repeated(tree: tpd.Tree): Boolean = tree match
      case tpd.Typed(body, _)              => repeated(body)
      case tpd.Inlined(_, scala.Nil, body) => repeated(body)
      case tpd.SeqLiteral(_, _)            => true
      case _                               => false

    def unrepeated(tree: tpd.Tree): scala.List[tpd.Tree] = tree match
      case tpd.Typed(body, _)              => unrepeated(body)
      case tpd.Inlined(_, scala.Nil, body) => unrepeated(body)
      case tpd.SeqLiteral(elements, _)     => elements
      case _                               => scala.Nil

    def arguments(tree: tpd.Tree): Optional[scala.List[tpd.Tree]] = tree match
      case tpd.Inlined(_, scala.Nil, body) => arguments(body)
      case tpd.Typed(body, _)              => arguments(body)
      case tpd.Block(scala.Nil, body)      => arguments(body)
      case tpd.Apply(inner: tpd.Apply, _)  => arguments(inner)

      case tpd.Apply(function, operands) if member(function, "apply") => operands match
        case scala.List(operand) if repeated(operand) => unrepeated(operand)
        case _ if !operands.exists(repeated(_))       => operands
        case _                                        => Unset

      case tpd.TypeApply(function, _) if member(function, "empty") => scala.Nil
      case reference: tpd.RefTree if vacant(reference.tpe)         => scala.Nil
      case _                                                       => Unset

    def values(trees: scala.List[tpd.Tree], done: scala.List[element]): Optional[List[element]] =
      if trees.isEmpty then List.from(done.reverse) else
        spliceable.splice(Universal.cast[Term of element](wrapTerm(trees.head))) match
          case Unset => Unset
          case value => values(trees.tail, Universal.cast[element](value) :: done)

    arguments(term.tree) match
      case Unset => Unset
      case trees => values(Universal.cast[scala.List[tpd.Tree]](trees), scala.Nil)

  // The terms of the fields of a value of a class, where a term makes one by its constructor
  // or by the `apply` of its companion, as an instance which is derived writes it and as it
  // is written by hand: `Motif(pattern, captures)`. For a type which has one value (`sole`),
  // it is no terms at all, where the term refers to that value. It is unset for a term which
  // is anything else.
  //
  // The class is known by its name alone, which is what a derivation has of it without the
  // type as a value: the term is already one of the type the instance is for, so the name
  // need only tell a class from the other variants of the sealed type it belongs to.
  def arguments(term: Term, name: Text, sole: Boolean)(using Quotes): Optional[Sequence[Term]] =
    given Contexts.Context = context

    def named(symbol: Symbols.Symbol): Boolean =
      symbol.exists && symbol.name.stripModuleClassSuffix.mangledString == name.s

    // Whether a tree is what a value of the class is made by.
    def maker(tree: tpd.Tree): Boolean = unapplied(tree) match
      case tpd.Select(tpd.New(tpt), _) => named(tpt.tpe.classSymbol)

      case function =>
        val symbol = function.symbol

        symbol.exists && symbol.name.mangledString == "apply" && named(symbol.owner)

    def wrapped(trees: scala.List[tpd.Tree]): Sequence[Term] =
      Sequence.from(trees.iterator.map(wrapTerm(_)))

    bare(term.tree) match
      case tpd.Apply(function, operands) if !sole && maker(function) => wrapped(operands)
      case tree: tpd.RefTree if sole && named(tree.symbol)           => wrapped(scala.Nil)
      case _                                                         => Unset

  // A tree without what is written around it and changes nothing of what it is. Where an
  // inline method was expanded, an argument it was given may have been bound to a value
  // first, and the value is then read as the argument it was bound to.
  private def bare(tree: tpd.Tree)(using Contexts.Context): tpd.Tree = tree match
    case tpd.Inlined(_, scala.Nil, body) => bare(body)
    case tpd.Typed(body, _)              => bare(body)
    case tpd.Block(scala.Nil, body)      => bare(body)

    case tpd.Inlined(_, bindings, body) if bindings.forall(_.isInstanceOf[tpd.ValDef]) =>
      def bound(symbol: Symbols.Symbol): Optional[tpd.Tree] =
        bindings.find(_.symbol == symbol) match
          case Some(binding: tpd.ValDef) => binding.rhs
          case _                         => Unset

      val unbind = new tpd.TreeMap:
        override def transform(tree: tpd.Tree)(using Contexts.Context): tpd.Tree = tree match
          case reference: tpd.Ident =>
            bound(reference.symbol) match
              case Unset => reference
              case value => Universal.cast[tpd.Tree](value)

          case _ =>
            super.transform(tree)

      bare(unbind.transform(body))

    case _ =>
      tree

  // What is applied, without the types it is applied to.
  private def unapplied(tree: tpd.Tree)(using Contexts.Context): tpd.Tree = bare(tree) match
    case tpd.TypeApply(function, _) => unapplied(function)
    case function                   => function

  // Whether a tree refers to the member of a given name of the object of a given name.
  private def member(tree: tpd.Tree, owner: String, name: String)(using Contexts.Context): Boolean =
    val symbol = tree.symbol

    symbol.exists && symbol.name.mangledString == name
    && symbol.owner.fullName.mangledString == owner

  // What a value which is present makes, and nothing for one which is absent.
  private def present[value, result](optional: Optional[value])(lambda: value => result)
  :   Optional[result] =

    optional match
      case Unset => Unset
      case value => lambda(Universal.cast[value](value))
