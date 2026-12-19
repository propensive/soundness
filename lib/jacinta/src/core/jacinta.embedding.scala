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
package jacinta

import scala.quoted.Quotes

import anticipation.*
import contingency.*
import denominative.*
import proscenium.dysasymptotics.linearSize
import fulminate.*
import gigantism.*
import gossamer.*
import hieroglyph.*
import murmuration.to
import prepositional.*
import rudiments.*
import vacuous.*

// A JSON document which is known as its reader is compiled, as the code which constructs the
// value it describes: `Json.embed[Map[Text, Property]]("/cataclysm/properties.json")` is the
// map itself, written out, in whatever calls it.
//
// The document is a resource on the classpath of the compilation, and need be nowhere else:
// what is compiled has the value and no trace of the document, and nothing parses JSON when it
// runs, on any platform. Nor does it need Jacinta, which is asked for only by the compiler.
//
// The type says what is taken from the document, and it is followed, not instantiated: the
// class of a value which is being compiled does not exist yet. A case class is made from the
// members of an object which have the names of its fields, and the rest are passed over; a
// `Map[Text, value]` is every member of an object, and a `List[(Text, value)]` is the same in
// the document's order; a `List[value]` is an array; and a `Text`,
// a `String`, a `Boolean`, an `Int`, a `Long` and a `Double` are themselves. A field with no
// member is `Unset` where its type admits that, or an empty list or map, and is otherwise an
// error, as is a member which is not what its type says.
//
// A method holds 64 KB of code and no more, which a table of a few hundred entries exceeds,
// so a list is constructed a run of elements at a time, each run in a method of its own.
object embedding:
  // How many elements one method constructs.
  private val run: Int = 48

  def embedded[result: Lucid](resource: Term of String): Macro[result] =
    def unwrap(term: Term): Term = term match
      case Term.Inlined(bindings, term) if bindings.nil => unwrap(term)
      case term                                         => term

    val path: String = unwrap(resource) match
      case Term.Literal(path: String) => path
      case _                          => halt(m"the resource to embed must be named by a literal")

    val stream = Optional(runtimeClass(this).getResourceAsStream(path)).or:
      halt(m"there is no resource ${path.tt} on the classpath of this compilation")

    val source: Text = try String(stream.readAllBytes(), "UTF-8").tt finally stream.close()

    abortive:
      import hieroglyph.codepages.utf8Codepage
      val ast: Json.Ast = Json.Ast.parse(source.in[Data], false)
      made(Type[result].dealias, ast, path.tt).narrow[result]

  private def admits[topic: Lucid](tpe: Type)(using Quotes): Boolean = Type[topic] <:< tpe

  // The list of some terms, each run of them constructed in a method of its own.
  private def listed[element: Lucid](terms: List[Term])(using Quotes): Term of List[element] =
    def runs(terms: List[Term]): List[List[Term]] =
      if terms.nil then Nil else terms.keep(run) :: runs(terms.skip(run))

    def one(terms: List[Term]): Term of List[element] =
      ' {
          def elements: List[element] =
            List[element](${Term.variadic[element](terms.map(_.narrow[element]))}*)

          elements
        }

    def all(runs: List[List[Term]]): Term of List[element] = runs match
      case Nil          => '{List[element]()}
      case last :: Nil  => one(last)
      case head :: tail => '{List.concat[element](${one(head)}, ${all(tail)})}

    all(runs(terms))

  private def made(tpe: Type, ast: Json.Ast, place: Text)(using Quotes, Tactic[Json.Error])
  :   Term =

    def wrong(expected: Text): Nothing =
      halt(m"$place is not $expected, which ${tpe.show} needs")

    if admits[Text](tpe) then
      if !ast.isString then wrong(t"a string")
      val text: Term of String = Term(ast.string.s)
      '{$text.tt}
    else if tpe =:= Type[String] then
      if !ast.isString then wrong(t"a string") else Term(ast.string.s)
    else if tpe =:= Type[Boolean] then
      if !ast.isBoolean then wrong(t"a boolean") else Term(ast.boolean)
    else if tpe =:= Type[Int] then
      if !ast.isNumber then wrong(t"a number") else Term(ast.long.toInt)
    else if tpe =:= Type[Long] then
      if !ast.isNumber then wrong(t"a number") else Term(ast.long)
    else if tpe =:= Type[Double] then
      if !ast.isNumber then wrong(t"a number") else Term(ast.double)
    else tpe.arguments match
      // An object is also the list of its members, each with its name, in the document's order.
      case element :: Nil if listOf(tpe, element) && ast.isObject =>
        element.dealias.arguments match
          case key :: member :: Nil if pairOf(element, key, member) =>
            member.absolve match
              case '[member] => listed[(Text, member)](pairs[member](ast, place))

          case _ =>
            wrong(t"an array")

      case element :: Nil if listOf(tpe, element) =>
        if !ast.isArray then wrong(t"an array")
        val elements: List[Json.Ast] = ast.array.to[List]

        element.absolve match
          case '[element] =>
            listed[element]:
              elements.indexed.map: (item, index) =>
                made(element, item, t"$place[${index.n0}]")

      case key :: member :: Nil if mapOf(tpe, key, member) =>
        if !ast.isObject then wrong(t"an object")

        member.absolve match
          case '[member] => '{${listed[(Text, member)](pairs[member](ast, place))}.to[Map]}

      case _ =>
        product(tpe, ast, place)

  // The members of an object, each a pair of its name and its value.
  private def pairs[member: Lucid](ast: Json.Ast, place: Text)(using Quotes, Tactic[Json.Error])
  :   List[Term] =

    val (names, members) = ast.obj

    names.to[List].zip(members.to[List]).map: (name, item) =>
      val label: Term of String = Term(name)
      val entry: Term of member = made(Type[member], item, t"$place.${name.tt}").narrow[member]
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

  private def product(tpe: Type, ast: Json.Ast, place: Text)(using Quotes, Tactic[Json.Error])
  :   Term =

    val owner: Symbol.Class = tpe.classSymbol.or:
      halt(m"$place cannot be embedded as ${tpe.show}, which is not a case class")

    if !ast.isObject then halt(m"$place is not an object, which ${tpe.show} needs")
    val (names, members) = ast.obj
    val named: List[(String, Json.Ast)] = names.to[List].zip(members.to[List])

    val arguments: List[Term] = owner.fields.map: field =>
      val fieldType: Type = tpe.memberType(field).dealias
      val name: Text = field.name

      named.seek(_(0) == name.s).lay(absent(fieldType, t"$place.$name")): (_, member) =>
        made(fieldType, member, t"$place.$name")

    Term.construct(tpe, arguments*)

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
