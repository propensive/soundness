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
package hellenism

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
import vacuous.*

object Embeddable:
  // What a document is, whatever its format, so far as a type can be made from it. A format
  // which has types for its scalars says which each is; one which has only text gives `Words`,
  // which is read as the number or the boolean a type asks for.
  //
  // `Entries` is whatever has parts with names: an object or a mapping, an XML element, a TEL
  // compound. A name may be had by several, as a repeated element is; and `atoms` are the parts
  // which have no name, the atoms of a compound or the text of an element.
  enum Datum:
    case Words(text: Text)
    case Whole(value: Long)
    case Real(value: Double)
    case Flag(value: Boolean)
    case Items(values: List[Datum])
    case Entries(atoms: List[Datum], members: List[(Text, Datum)])
    case Absent

  // An instance for a format whose documents are read as a `Datum`, which the type is then
  // followed through:
  //
  //  -  a case class is made from `Entries`. Its atoms are its first fields, in order; every
  //     other field is the member which has its name, or its name in kebab-case. A field
  //     which is a list is every member of that name, or the items of the only one
  //  -  a `Map[Text, value]` is every member of `Entries`, and a `List[(Text, value)]` is the
  //     same in the document's order
  //  -  a `List[value]` is `Items`, or the value of every member of `Entries`
  //  -  a `Text`, a `String`, a `Boolean`, an `Int`, a `Long` and a `Double` are themselves
  //
  // A field with no member is `Unset` where its type admits that, or an empty list or map,
  // and is otherwise an error, as is a part which is not what its type says. A list of any
  // length is constructed a run of elements at a time (`Term.listed`).
  trait Structural extends Embeddable:
    def datum(content: Text, locus: Text)(using Quotes): Datum

    def embed(target: Type, content: Text, locus: Text)(using Quotes): Term =
      made(target.dealias, datum(content, locus), locus)

  import Datum.*

  private def admits[topic: Lucid](tpe: Type)(using Quotes): Boolean = Type[topic] <:< tpe

  // The text of a part which is a scalar, or has nothing but one.
  private def scalar(datum: Datum): Optional[Text] = datum match
    case Words(text)                   => text
    case Entries(List(Words(text)), _) => text
    case _                             => Unset

  private def integer(text: Text): Optional[Long] = safely(text.s.trim.nn.toLong)
  private def number(text: Text): Optional[Double] = safely(text.s.trim.nn.toDouble)

  private def describe(datum: Datum): Text = datum match
    case Words(_)      => t"text"
    case Whole(_)      => t"an integer"
    case Real(_)       => t"a number"
    case Flag(_)       => t"a boolean"
    case Items(_)      => t"a sequence"
    case Entries(_, _) => t"a structure"
    case Absent        => t"nothing"

  private def made(tpe: Type, datum: Datum, place: Text)(using Quotes): Term =
    def wrong(expected: Text): Nothing =
      halt(m"$place is ${describe(datum)} and not $expected, which ${tpe.show} needs")

    def words: Text = datum match
      case Whole(value) => java.lang.Long.toString(value).nn.tt
      case Real(value)  => java.lang.Double.toString(value).nn.tt
      case Flag(value)  => (if value then "true" else "false").tt
      case other        => scalar(other).or(wrong(t"text"))

    def whole: Long = datum match
      case Whole(value) => value
      case other        => scalar(other).let(integer(_)).or(wrong(t"an integer"))

    def real: Double = datum match
      case Whole(value) => value.toDouble
      case Real(value)  => value
      case other        => scalar(other).let(number(_)).or(wrong(t"a number"))

    def flag: Boolean = datum match
      case Flag(value) => value

      case other => scalar(other).let(_.s.trim.nn) match
        case "true"  => true
        case "false" => false
        case _       => wrong(t"a boolean")

    if admits[Text](tpe) then
      val text: Term of String = Term(words.s)
      '{$text.tt}
    else if tpe =:= Type[String] then
      Term(words.s)
    else if tpe =:= Type[Boolean] then
      Term(flag)
    else if tpe =:= Type[Int] then
      Term(whole.toInt)
    else if tpe =:= Type[Long] then
      Term(whole)
    else if tpe =:= Type[Double] then
      Term(real)
    else
      tpe.arguments match
        case element :: Nil if listOf(tpe, element) =>
          val pair: List[Type] = element.dealias.arguments match
            case key :: member :: Nil if pairOf(element.dealias, key, member) => List(member)
            case _                                                            => Nil

          (datum, pair) match
            case (Entries(_, members), member :: Nil) =>
              member.absolve match
                case '[member] => Term.listed[(Text, member)](pairs[member](members, place))

            case (Entries(_, members), _) =>
              element.absolve match
                case '[element] =>
                  Term.listed[element]:
                    members.map: (name, item) => made(element, item, t"$place.$name")

            case (Items(values), _) =>
              element.absolve match
                case '[element] =>
                  Term.listed[element]:
                    values.indexed.map: (item, index) => made(element, item, t"$place[${index.n0}]")

            case _ =>
              wrong(t"a sequence")

        case key :: member :: Nil if mapOf(tpe, key, member) =>
          datum match
            case Entries(_, members) =>
              member.absolve match
                case '[member] =>
                  '{${Term.listed[(Text, member)](pairs[member](members, place))}.to[Map]}

            case _ =>
              wrong(t"a structure")

        case _ =>
          product(tpe, datum, place)

  // The members of a structure, each a pair of its name and its value.
  private def pairs[member: Lucid](members: List[(Text, Datum)], place: Text)(using Quotes)
  :   List[Term] =

    members.map: (name, item) =>
      val label: Term of String = Term(name.s)
      val entry: Term of member = made(Type[member], item, t"$place.$name").narrow[member]
      '{($label.tt, $entry)}

  private def pairOf(tpe: Type, key: Type, member: Type)(using Quotes): Boolean =
    key =:= Type[Text] && member.absolve.match
      case '[member] => tpe =:= Type[(Text, member)]

  private def listOf(tpe: Type, element: Type)(using Quotes): Boolean =
    element.absolve match
      case '[element] => tpe =:= Type[List[element]]

  private def mapOf(tpe: Type, key: Type, member: Type)(using Quotes): Boolean =
    key =:= Type[Text] && member.absolve.match
      case '[member] => tpe =:= Type[Map[Text, member]]

  // A name as it is written where words are joined by hyphens: `firstName` is `first-name`.
  private def kebab(name: Text): Text = name.uncamel.kebab

  private def product(tpe: Type, datum: Datum, place: Text)(using Quotes): Term =
    val owner: Symbol.Class = tpe.classSymbol.or:
      halt(m"$place cannot be embedded as ${tpe.show}, which is not a case class")

    val (atoms: List[Datum], members: List[(Text, Datum)]) = datum match
      case Entries(atoms, members) => (atoms, members)

      case other =>
        halt(m"$place is ${describe(other)}, and ${tpe.show} needs a structure")

    val fields: List[Symbol.Field] = owner.fields

    if atoms.size > fields.size
    then halt(m"$place has more parts without a name than ${tpe.show} has fields")

    val positional: List[Term] = fields.zip(atoms).map: (field, atom) =>
      made(tpe.memberType(field).dealias, atom, t"$place.${field.name}")

    val named: List[Term] = fields.skip(atoms.size).map: field =>
      val fieldType: Type = tpe.memberType(field).dealias
      val name: Text = field.name
      val alternative: Text = kebab(name)

      val found: List[Datum] = members.bind: (label, item) =>
        if label == name || label == alternative then List(item) else Nil

      val repeated: Boolean = fieldType.arguments match
        case element :: Nil => listOf(fieldType, element)
        case _              => false

      // A list of pairs is the named parts of one structure, and not one part for each pair.
      val paired: Boolean = repeated && fieldType.arguments.match
        case element :: Nil => element.dealias.arguments match
          case key :: member :: Nil => pairOf(element.dealias, key, member)
          case _                    => false

        case _ =>
          false

      found match
        case Nil                           => absent(fieldType, t"$place.$name")
        case Absent :: Nil                 => absent(fieldType, t"$place.$name")
        case (items @ Items(_)) :: Nil     => made(fieldType, items, t"$place.$name")

        case (entries @ Entries(_, _)) :: Nil if paired =>
          made(fieldType, entries, t"$place.$name")

        case several if repeated           => made(fieldType, Items(several), t"$place.$name")
        case single :: Nil                 => made(fieldType, single, t"$place.$name")
        case _                             => halt(m"$place has more than one $name")

    Term.construct(tpe, List(positional, named).bind { terms => terms }*)

  // What a field is when the document has no member for it.
  private def absent(tpe: Type, place: Text)(using Quotes): Term =
    if admits[Unset.type](tpe) then '{Unset}
    else tpe.arguments match
      case element :: Nil if listOf(tpe, element) =>
        element.absolve match
          case '[element] => '{List[element]()}

      case key :: member :: Nil if mapOf(tpe, key, member) =>
        member.absolve match
          case '[member] => '{Map[Text, member]()}

      case _ =>
        halt(m"$place is not in the document, and ${tpe.show} cannot be without it")

// A format is embeddable where a resource in it, which is known as its reader is compiled, can
// be written out as the code which constructs the value it describes:
// `cp"/plays.json".embed[List[Play] in Json]` is the list itself, in whatever calls it, and
// what is compiled has no trace of the resource, and nothing which reads its format.
//
// An instance does its work as a macro is expanded, so it is a value the compiler must have:
// it is a given of an object which is already compiled, as that of a format's companion is,
// and is evaluated there. It is given the type which is asked for, to follow and not to
// instantiate, since the class of a value which is being compiled does not exist yet; the text
// of the resource; and the path the resource has, to say where it is wrong.
trait Embeddable extends Typeclass:
  def embed(target: Type, content: Text, locus: Text)(using Quotes): Term
