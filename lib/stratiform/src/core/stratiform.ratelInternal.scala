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
package stratiform

import scala.quoted.Quotes

import anticipation.*
import contingency.*
import fulminate.*
import gigantism.*
import polyvinyl.*
import prepositional.*
import vacuous.*

// The macro behind `Ratel.Provider#apply`.
object ratelInternal:
  // The root of an open image as a record of the provider `self`. The record is polyvinyl's;
  // what is decided here is the context its members are read in, which is a reader with the
  // brand of the one given, so that a record is read through the reader it came from. The
  // reader and the tactic are capabilities, each a term known by its bound.
  def record[self: Lucid]
    ( provider: Term of Ratel.Provider,
      reader:   Term of (? <: Ratel.Reader),
      tactic:   Term of (? <: Tactic[Ratel.Error]) )
    ( using Quotes )
  :   Term of (? <: Record) =

    // The brand is the `Topic` of the reader the call is given, which must be a stable path
    // for a type to be selected from it: the reader of an `open[Ratel]` block is.
    val path = reader.underlying.tpe

    val brand: Type =
      if !path.singleton then halt(m"the reader of the image must be a stable value")
      else path.typeMember("Topic".tt).or(halt(m"the reader of the image has no brand"))

    brand.absolve match
      case '[brand] =>
        Specification.recordWith
          [ self, Ratel.Cell, Ratel.Reader of brand, Ratel.Provider, Ratel.Error ]
          ( '{Ratel.Provider.root($provider)(using $reader, $tactic)} )

  // The type a member of a record is read as, without the context it is read in, and without
  // what makes it optional or repeated: the type of one value of it.
  private def member[record: Lucid](name: String)(using Quotes): Type =
    def find(tpe: Type): Optional[Type] = tpe.dealias match
      case Type.Refinement(parent, label, info) => if label.s == name then info else find(parent)
      case _                                    => Unset

    def table(tpe: Type): Boolean =
      tpe.symbol.lay(false): symbol =>
        Type[Ratel.Table[?, ?]].symbol.lay(false)(_ == symbol)

    def single(tpe: Type): Type = tpe.dealias match
      case Type.Contextual(_, result) =>
        single(result)

      case Type.Union(left, right) =>
        if left =:= Type[vacuous.Unset] then single(right)
        else if right =:= Type[vacuous.Unset] then single(left)
        else tpe

      case Type.Applied(_, _, element) if table(tpe.dealias) =>
        single(element)

      case Type.Applied(_, element) if tpe <:< Type[proscenium.List[Any]] =>
        single(element)

      case other =>
        other

    single(find(Type[record]).or(halt(m"the record has no member ${name.tt}")))

  // A step of a path, to a member which is itself a record.
  def descend[record: Lucid](path: Term of Ratel.Path[record], name: Term of String)
    ( using Quotes )
  :   Term of (? <: Ratel.Path[Any]) =

    val keyword = name.value.or(halt(m"the name of a member must be a literal"))

    member[record](keyword) match
      case '[type inner <: Record; inner] =>
        '{new Ratel.Path[inner](${Term(keyword)}.tt :: $path.keywords)}

      case _ =>
        halt(m"the member ${keyword.tt} is not a record, so a path cannot go through it")

  // The end of a path, at a scalar, and the value sought there, which must have the type the
  // scalar is read as.
  def query[record: Lucid, value: Lucid]
    ( path: Term of Ratel.Path[record], name: Term of String, value: Term of value )
    ( using Quotes )
  :   Term of Ratel.Query =

    val keyword = name.value.or(halt(m"the name of a member must be a literal"))
    val scalar = member[record](keyword)

    if !(Type[value] <:< scalar) then
      val expected = scalar.show
      val found = Type[value].widen.show
      halt(m"the member ${keyword.tt} is read as $expected, but the value sought is a $found")

    val text: Term of Text = value match
      case '{$text: Text}     => text
      case '{$number: Int}    => '{$number.toString.tt}
      case '{$number: Long}   => '{$number.toString.tt}
      case '{$number: Double} => '{$number.toString.tt}

      case _ =>
        val encodable = Term.summon[value is Encodable in Text].or:
          val shown = Type[value].widen.show
          halt(m"a $shown cannot be sought, since it is not Encodable in Text")

        '{$encodable.encoded($value)}

    '{Ratel.Query(${Term(keyword)}.tt :: $path.keywords, $text)}
