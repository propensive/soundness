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
package caesura

import scala.quoted.Quotes

import anticipation.*
import contingency.*
import denominative.*
import fulminate.*
import gigantism.*
import gossamer.*
import hellenism.*
import murmuration.to
import prepositional.*
import proscenium.dysasymptotics.linearSize
import rudiments.*
import turbulence.*
import vacuous.*

// A sheet of delimited text which is known as its reader is compiled, as the code which
// constructs the list of its rows: `Dsv.embed[List[Entity]](cp"/honeycomb/entities.tsv")` is
// the list itself, written out, in whatever calls it.
//
// The sheet is a resource on the classpath of the compilation, and need be nowhere else: what
// is compiled has the rows and no trace of the sheet, and nothing parses it when it runs, on
// any platform. Nor does it need Caesura, which is asked for only by the compiler.
//
// The type is a list of a case class, or of a tuple, and it is followed, not instantiated: the
// class of a value which is being compiled does not exist yet. Each row is one, whose fields
// are the row's cells, in order: a `Text`, a `String`, a `Boolean`, an `Int`, a `Long` or a
// `Double`. A row with fewer cells than the class has fields is an error, as is a cell which
// is not what its field's type says; a row with no cells at all, as the last line of a file
// is, is passed over, and so is the heading of a format which has one.
//
// The sheet's format is the `Dsv.Format` in scope where it is embedded, as it is for a sheet
// which is read as a program runs; but its value is needed as the program is compiled. So it
// is a given which is already compiled, such as `dsvFormats.tsvFormat`, which is evaluated
// here; or an `inline given`, or a given local to a method, which is defined as
// `Dsv.Format(…)` with every argument a literal, and is read from its definition.
object embedding:
  def embedded[result: Lucid](resource: Term of Resource): Macro[result] =
    val path: Text = hellenism.internal.locus(resource)
    val source: Text = hellenism.internal.content(resource)

    val format: Dsv.Format =
      resolved:
        Term.summon[Dsv.Format].or:
          halt(m"a sheet is embedded in the format of a contextual Dsv.Format, and there is none")

    val tpe: Type = Type[result].dealias

    val element: Type = tpe.arguments match
      case element :: Nil => element.dealias
      case _              => halt(m"a sheet is a list of its rows, which ${tpe.show} is not")

    val owner: Symbol.Class = element.classSymbol.or:
      halt(m"a row cannot be embedded as ${element.show}, which is not a case class")

    val fields: List[Type] = owner.fields.map { field => element.memberType(field).dealias }

    abortive:
      given Dsv.Format = format.copy(header = false)
      val skipped: Int = if format.header then 1 else 0
      val rows: List[Dsv] = source.read[Sheet].rows.to[List].skip(skipped)

      val made: List[Term] = rows.indexed.bind: (row, index) =>
        val cells: List[Text] = row.data.to[List]
        val place: Text = t"$path, row ${index.n1}"

        if cells.nil || cells == List(t"") then Nil else
          if cells.size < fields.size then
            halt(m"$place has fewer cells than ${element.show} has fields")

          List(Term.construct(element, fields.zip(cells).map(cell(_, _, place))*))

      element.absolve match
        case '[element] =>
          val list: Term of List[element] = Term.listed[element](made)
          list.narrow[result]

  // The format a term is, which the macro must have as a value.
  private def resolved(term: Term)(using Quotes): Dsv.Format =
    def unwrap(term: Term): Term = term match
      case Term.Inlined(bindings, term) if bindings.nil => unwrap(term)
      case term                                         => term

    def written(term: Term): Optional[Dsv.Format] = unwrap(term) match
      case Term.Apply(_, arguments*) => arguments.to[List].map(unwrap) match
        case List(header, delimiter, quote, escape) =>
          (header, delimiter, quote, escape) match
            case (Term.Literal(header: Boolean), Term.Literal(delimiter: Char),
                  Term.Literal(quote: Char), Term.Literal(escape: Char)) =>
              Dsv.Format(header, delimiter, quote, escape)

            case _ =>
              Unset

        case _ =>
          Unset

      case _ =>
        Unset

    // The name of the class which is compiled from an object, or from a package's own members.
    def binaryName(symbol: Symbol): Optional[Text] = symbol.owner.let: owner =>
      owner match
        case owner: Symbol.Package =>
          if owner.root then symbol.name else t"${owner.fullName}.${symbol.name}"

        case owner: Symbol.Module =>
          binaryName(owner).let: prefix => t"$prefix$$${symbol.name}"

        case _ =>
          Unset

    // The value of a member of an object which is on the classpath of the compilation.
    def compiled(symbol: Symbol): Optional[Dsv.Format] = symbol.owner.let: owner =>
      owner match
        case owner: Symbol.Module => binaryName(owner).let: name =>
          try
            val loader = runtimeClass(this).getClassLoader
            val module = Class.forName(name.s+"$", true, loader).nn
            val instance = module.getField("MODULE$").nn.get(null).nn

            module.getMethod(symbol.name.s).nn.invoke(instance) match
              case format: Dsv.Format => format
              case _                  => Unset
          catch case error: ReflectiveOperationException => Unset

        case _ =>
          Unset

    def defined(symbol: Symbol): Optional[Dsv.Format] = symbol match
      case field: Symbol.Field   => field.body.let(written)
      case method: Symbol.Method => method.body.let(written)
      case _                     => Unset

    written(term).or:
      unwrap(term).symbol.let: symbol => defined(symbol).or(compiled(symbol))

    . or:
        halt:
          m"""
            the format ${term.show} of an embedded sheet must be a given of an object which is
            already compiled, or be defined as Dsv.Format(…) with literal arguments
          """

  private def cell(tpe: Type, text: Text, place: Text)(using Quotes): Term =
    def wrong(expected: Text): Nothing =
      halt(m"the cell $text of $place is not $expected, which ${tpe.show} needs")

    val content: Term of String = Term(text.s)

    if Type[Text] <:< tpe then '{$content.tt}
    else if tpe =:= Type[String] then content
    else if tpe =:= Type[Boolean] then text match
      case t"true"  => Term(true)
      case t"false" => Term(false)
      case _        => wrong(t"true or false")
    else if tpe =:= Type[Int] then
      Term(safely(text.s.toInt).or(wrong(t"an integer")))
    else if tpe =:= Type[Long] then
      Term(safely(text.s.toLong).or(wrong(t"an integer")))
    else if tpe =:= Type[Double] then
      Term(safely(text.s.toDouble).or(wrong(t"a number")))
    else halt(m"a cell cannot be embedded as ${tpe.show}")
