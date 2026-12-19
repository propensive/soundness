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
import murmuration.to
import prepositional.*
import proscenium.dysasymptotics.linearSize
import rudiments.*
import turbulence.*
import vacuous.*

// A sheet of delimited text which is known as its reader is compiled, as the code which
// constructs the list of its rows: `Dsv.embed[List[Entity]]("/honeycomb/entities.tsv", '\t',
// '"')` is the list itself, written out, in whatever calls it.
//
// The sheet is a resource on the classpath of the compilation, and need be nowhere else: what
// is compiled has the rows and no trace of the sheet, and nothing parses it when it runs, on
// any platform. Nor does it need Caesura, which is asked for only by the compiler.
//
// The type is a list of a case class, or of a tuple, and it is followed, not instantiated: the
// class of a value which is being compiled does not exist yet. Each row is one, whose fields
// are the row's cells, in order: a `Text`, a `String`, a `Boolean`, an `Int`, a `Long` or a
// `Double`. A sheet has no heading. A row with fewer cells than the class has fields is an
// error, as is a cell which is not what its field's type says; a row with no cells at all, as
// the last line of a file is, is passed over.
//
// The delimiter and the quote are given as literals. A sheet in which no cell is quoted, and
// a cell may begin with a quote, is read with a quote no cell has, such as `'\u0000'`.
object embedding:
  def embedded[result: Lucid]
    ( resource: Term of String, delimiter: Term of Char, quote: Term of Char )
  :   Macro[result] =

    def unwrap(term: Term): Term = term match
      case Term.Inlined(bindings, term) if bindings.nil => unwrap(term)
      case term                                         => term

    def literal[constant](term: Term, name: Text)(using Typeable[constant]): constant =
      unwrap(term) match
        case Term.Literal(constant: constant) => constant
        case _                                => halt(m"a sheet's $name must be a literal")

    val path: String = literal[String](resource, t"resource")
    val separator: Char = literal[Char](delimiter, t"delimiter")
    val mark: Char = literal[Char](quote, t"quote")
    val format = Dsv.Format(false, separator, mark, mark)

    val stream = Optional(runtimeClass(this).getResourceAsStream(path)).or:
      halt(m"there is no resource ${path.tt} on the classpath of this compilation")

    val source: Text = try String(stream.readAllBytes(), "UTF-8").tt finally stream.close()
    val tpe: Type = Type[result].dealias

    val element: Type = tpe.arguments match
      case element :: Nil => element.dealias
      case _              => halt(m"a sheet is a list of its rows, which ${tpe.show} is not")

    val owner: Symbol.Class = element.classSymbol.or:
      halt(m"a row cannot be embedded as ${element.show}, which is not a case class")

    val fields: List[Type] = owner.fields.map { field => element.memberType(field).dealias }

    abortive:
      given Dsv.Format = format
      val rows: List[Dsv] = source.read[Sheet].rows.to[List]

      val made: List[Term] = rows.indexed.bind: (row, index) =>
        val cells: List[Text] = row.data.to[List]
        val place: Text = t"${path.tt}, row ${index.n1}"

        if cells.nil || cells == List(t"") then Nil else
          if cells.size < fields.size then
            halt(m"$place has fewer cells than ${element.show} has fields")

          List(Term.construct(element, fields.zip(cells).map(cell(_, _, place))*))

      element.absolve match
        case '[element] =>
          val list: Term of List[element] = Term.listed[element](made)
          list.narrow[result]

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
