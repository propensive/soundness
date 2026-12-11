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

import scala.quoted.{Expr, Quotes, ToExpr, Varargs}
import scala.reflect.ClassTag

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

  given option: [value: {Lucid, Quotable}] => Option[value] is Quotable =
    stock(using ToExpr.OptionToExpr[value](using summon[Lucid[value]], lifting[value]))

  // For the standard library's lists and sequences, which a macro whose generated code still
  // works in them holds: transitional, until those macros work in Soundness's own collections.
  given stdlibList: [element: {Lucid, Quotable}] => scala.List[element] is Quotable =
    stock(using ToExpr.ListToExpr[element](using summon[Lucid[element]], lifting[element]))

  given stdlibSeq: [element: {Lucid, Quotable}] => scala.Seq[element] is Quotable =
    stock(using ToExpr.SeqToExpr[element](using summon[Lucid[element]], lifting[element]))

  given text: Text is Quotable = new Quotable:
    type Self = Text
    def quote(text: Text)(using Quotes): Term of Text = '{Text(${Expr(text.s)})}.term

  given pair: [left: {Lucid, Quotable}, right: {Lucid, Quotable}]
  =>  (left, right) is Quotable =

    val lift = ToExpr.Tuple2ToExpr[left, right]
      ( using summon[Lucid[left]], lifting[left], summon[Lucid[right]], lifting[right] )

    stock(using lift)

  given list: [element: {Lucid, Quotable as quotable}] => List[element] is Quotable =
    new Quotable:
      type Self = List[element]

      def quote(list: List[element])(using Quotes): Term of List[element] =
        Term.list[element](list.map(quotable.quote(_)))

  given sequence: [element: {Lucid, Quotable as quotable}] => Sequence[element] is Quotable =
    new Quotable:
      type Self = Sequence[element]

      def quote(sequence: Sequence[element])(using Quotes): Term of Sequence[element] =
        val elements = Term.varargs[element](terms(Sequence.iterator(sequence)))
        '{Sequence[element](${elements.expr}*)}.term

  // Writing a chain out forces the whole of it, since a term which is constant cannot be
  // lazy: this is for a finite chain which a macro has already made.
  given chain: [element: {Lucid, Quotable as quotable}] => Chain[element] is Quotable =
    new Quotable:
      type Self = Chain[element]

      def quote(chain: Chain[element])(using Quotes): Term of Chain[element] =
        val elements = Term.varargs[element](terms(Chain.iterator(chain)))
        '{Chain[element](${elements.expr}*)}.term

  given set: [element: {Lucid, Quotable as quotable}] => Set[element] is Quotable =
    new Quotable:
      type Self = Set[element]

      def quote(set: Set[element])(using Quotes): Term of Set[element] =
        val instance = discernible[element]
        val elements = Term.varargs[element](terms(Set.iterator(set)))
        '{Set[element](${elements.expr}*)(using ${instance.expr})}.term

  given map: [key: {Lucid, Quotable}, value: {Lucid, Quotable}] => Map[key, value] is Quotable =
    new Quotable:
      type Self = Map[key, value]

      def quote(map: Map[key, value])(using Quotes): Term of Map[key, value] =
        val instance = discernible[key]
        val entries = Term.varargs[(key, value)](terms(Map.iterator(map)))
        '{Map[key, value](${entries.expr}*)(using ${instance.expr})}.term

  given ledger: [key: {Lucid, Quotable}, value: {Lucid, Quotable}]
  =>  Ledger[key, value] is Quotable =
    new Quotable:
      type Self = Ledger[key, value]

      def quote(ledger: Ledger[key, value])(using Quotes): Term of Ledger[key, value] =
        val instance = discernible[key]
        val entries = Term.varargs[(key, value)](terms(Ledger.iterator(ledger)))
        '{Ledger[key, value](${entries.expr}*)(using ${instance.expr})}.term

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
