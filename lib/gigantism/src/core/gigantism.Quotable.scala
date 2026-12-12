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

import scala.quoted.{Expr, Quotes, ToExpr}
import scala.reflect.ClassTag

import dotty.tools.dotc.ast.tpd
import dotty.tools.dotc.core.{Contexts, Types}

import anticipation.*
import murmuration.*
import prepositional.*
import vacuous.*

// A type is quotable where a value of it, which a macro holds, can be written out as a term:
// the term which, where the macro is expanded, is that value again. `Term(value)` makes it. An
// instance for a collection writes the collection's own literal — `List(1, 2, 3)` — from the
// terms of its elements, so the code a macro generates mentions no type its author did not.
//
// The instances for the types of Proscenium and Anticipation are here, and not with those
// types, which are defined beneath this library.
trait Quotable extends scala.caps.Pure:
  type Self
  def quote(value: Self)(using Quotes): Term of Self

object Quotable:
  // An instance made from what writes a value out.
  private[gigantism] def apply[value](lambda: (value, Quotes) -> Term of value)
  :   value is Quotable =

    new Quotable:
      type Self = value
      def quote(value: value)(using quotes: Quotes): Term of value = lambda(value, quotes)

  // An instance which the compiler's own lifting provides, for a type of the standard library.
  private def stock[value](using lift: ToExpr[value]): value is Quotable = new Quotable:
    type Self = value
    def quote(value: value)(using Quotes): Term of value = lift(value).term

  // The compiler's lifting of a type which has an instance, for the tuples, whose own lifting
  // asks for it.
  private def lifting[value](using quotable: value is Quotable): ToExpr[value] = new ToExpr[value]:
    def apply(value: value)(using Quotes): Expr[value] = quotable.quote(value).expr

  // Each is for the type and for its subtypes, which are the types of its literals.
  given boolean: [value <: Boolean] => value is Quotable = stock
  given byte: [value <: Byte] => value is Quotable = stock
  given short: [value <: Short] => value is Quotable = stock
  given int: [value <: Int] => value is Quotable = stock
  given long: [value <: Long] => value is Quotable = stock
  given float: [value <: Float] => value is Quotable = stock
  given double: [value <: Double] => value is Quotable = stock
  given char: [value <: Char] => value is Quotable = stock
  given string: [value <: String] => value is Quotable = stock

  given stringContext: StringContext is Quotable = stock
  given bigInt: BigInt is Quotable = stock
  given bigDecimal: BigDecimal is Quotable = stock
  given classObject: [value <: Class[?]] => value is Quotable = stock

  // An instance for a type which takes others asks for the evidence of those, and asks for
  // it late: as what gives it where there are `Quotes`, which is when a value is written and
  // not when the instance is found. An instance is found where a type is declared to derive
  // one, and there is nothing there to make a `Lucid` from.
  given option: [value: Quotable] => (lucid: Quotes ?-> Lucid[value]) => Option[value] is Quotable =
    new Quotable:
      type Self = Option[value]

      def quote(option: Option[value])(using Quotes): Term of Option[value] =
        ToExpr.OptionToExpr[value](using lucid, lifting[value])(option).term

  // For the standard library's lists and sequences, which a macro whose generated code still
  // works in them holds: transitional, until those macros work in Soundness's own collections.
  given stdlibList: [element: Quotable] => (lucid: Quotes ?-> Lucid[element])
  =>  scala.List[element] is Quotable =
    new Quotable:
      type Self = scala.List[element]

      def quote(list: scala.List[element])(using Quotes): Term of scala.List[element] =
        ToExpr.ListToExpr[element](using lucid, lifting[element])(list).term

  given stdlibSeq: [element: Quotable] => (lucid: Quotes ?-> Lucid[element])
  =>  scala.Seq[element] is Quotable =
    new Quotable:
      type Self = scala.Seq[element]

      def quote(sequence: scala.Seq[element])(using Quotes): Term of scala.Seq[element] =
        ToExpr.SeqToExpr[element](using lucid, lifting[element])(sequence).term

  given text: Text is Quotable = new Quotable:
    type Self = Text
    def quote(text: Text)(using Quotes): Term of Text = '{Text(${Expr(text.s)})}.term

  given pair: [left: Quotable, right: Quotable]
  =>  ( leftLucid: Quotes ?-> Lucid[left], rightLucid: Quotes ?-> Lucid[right] )
  =>  (left, right) is Quotable =
    new Quotable:
      type Self = (left, right)

      def quote(pair: (left, right))(using Quotes): Term of (left, right) =
        val lift = ToExpr.Tuple2ToExpr[left, right]
          ( using leftLucid, lifting[left], rightLucid, lifting[right] )

        lift(pair).term

  given list: [element: Quotable as quotable] => (lucid: Quotes ?-> Lucid[element])
  =>  List[element] is Quotable =
    new Quotable:
      type Self = List[element]

      def quote(list: List[element])(using Quotes): Term of List[element] =
        given Lucid[element] = lucid
        Term.list[element](list.map(quotable.quote(_)))

  // A frozen array, which is written with the `ClassTag` of its elements, found where the
  // macro is expanded.
  given array: [element: Quotable as quotable] => (lucid: Quotes ?-> Lucid[element])
  =>  (Array[element]^{}) is Quotable =
    new Quotable:
      type Self = Array[element]^{}

      def quote(array: Array[element]^{})(using Quotes): Term of (Array[element]^{}) =
        given Lucid[element] = lucid
        val terms: List[Term of element] = array.fold(List[Term of element]()): (terms, next) =>
          List.append(terms, quotable.quote(next))

        Term.arrayOf[element](terms)

  given sequence: [element: Quotable as quotable] => (lucid: Quotes ?-> Lucid[element])
  =>  Sequence[element] is Quotable =
    new Quotable:
      type Self = Sequence[element]

      def quote(sequence: Sequence[element])(using Quotes): Term of Sequence[element] =
        given Lucid[element] = lucid
        val elements = Term.variadic[element](terms(Sequence.iterator(sequence)))
        '{Sequence[element](${elements.expr}*)}.term

  // Writing a chain out forces the whole of it, since a term which is constant cannot be
  // lazy: this is for a finite chain which a macro has already made.
  given chain: [element: Quotable as quotable] => (lucid: Quotes ?-> Lucid[element])
  =>  Chain[element] is Quotable =
    new Quotable:
      type Self = Chain[element]

      def quote(chain: Chain[element])(using Quotes): Term of Chain[element] =
        given Lucid[element] = lucid
        val elements = Term.variadic[element](terms(Chain.iterator(chain)))
        '{Chain[element](${elements.expr}*)}.term

  given set: [element: Quotable as quotable] => (lucid: Quotes ?-> Lucid[element])
  =>  Set[element] is Quotable =
    new Quotable:
      type Self = Set[element]

      def quote(set: Set[element])(using Quotes): Term of Set[element] =
        given Lucid[element] = lucid
        val instance = discernible[element]
        val elements = Term.variadic[element](terms(Set.iterator(set)))
        '{Set[element](${elements.expr}*)(using ${instance.expr})}.term

  given map: [key: Quotable, value: Quotable]
  =>  ( keyLucid: Quotes ?-> Lucid[key], valueLucid: Quotes ?-> Lucid[value] )
  =>  Map[key, value] is Quotable =
    new Quotable:
      type Self = Map[key, value]

      def quote(map: Map[key, value])(using Quotes): Term of Map[key, value] =
        given Lucid[key] = keyLucid
        given Lucid[value] = valueLucid
        val instance = discernible[key]
        val entries = Term.variadic[(key, value)](terms(Map.iterator(map)))
        '{Map[key, value](${entries.expr}*)(using ${instance.expr})}.term

  given ledger: [key: Quotable, value: Quotable]
  =>  ( keyLucid: Quotes ?-> Lucid[key], valueLucid: Quotes ?-> Lucid[value] )
  =>  Ledger[key, value] is Quotable =
    new Quotable:
      type Self = Ledger[key, value]

      def quote(ledger: Ledger[key, value])(using Quotes): Term of Ledger[key, value] =
        given Lucid[key] = keyLucid
        given Lucid[value] = valueLucid
        val instance = discernible[key]
        val entries = Term.variadic[(key, value)](terms(Ledger.iterator(ledger)))
        '{Ledger[key, value](${entries.expr}*)(using ${instance.expr})}.term

  // The term which makes a value of a class from the terms of its fields, in the order its
  // first clause of parameters takes them: `new Motif(pattern, captures)`. For a type which
  // has one value — an object, or a case of an enumeration which takes nothing — it is the
  // reference to that value. This is what an instance which is derived writes.
  def construction[product: Lucid](fields: List[Term])(using Quotes): Term of product =
    given Contexts.Context = context
    val tpe = subject(Type[product].rawType)

    val tree: tpd.Tree = tpe match
      case reference: Types.TermRef => tpd.ref(reference)
      case _                        => tpd.New(tpe, List.iterator(fields).map(_.tree).toList)

    Universal.cast[Term of product](positioned[Term](tree))

  // The type a derivation is of: Wisteria derives a class as that class `& Product`, and a
  // variant as itself `&` the type it is a variant of, each of which is the narrower type
  // alone.
  private[gigantism] def subject(tpe: Types.Type)(using Contexts.Context): Types.Type =
    tpe.dealias match
      case Types.AndType(left, right) =>
        if left <:< right then subject(left)
        else if right <:< left then subject(right)
        else tpe.dealias

      case other =>
        other

  // The term of each of some values, in order.
  private def terms[element](elements: scala.collection.Iterator[element])
    ( using quotable: element is Quotable, quotes: Quotes )
  :   List[Term of element] =

    List.from(elements.map(quotable.quote(_)))

  // The instance by which the elements of a set, or the keys of a map, are told apart, found
  // where the macro is expanded: the collection is made again there, and needs it.
  private def discernible[key: Lucid](using quotes: Quotes): Term of (key is Discernible) =
    Term.summon[key is Discernible] match
      case Unset =>
        quotes.reflect.report.errorAndAbort
          ( "gigantism: the keys of a collection which is quoted must have a Discernible instance" )

      case instance =>
        Universal.cast[Term of (key is Discernible)](instance)
