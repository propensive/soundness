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
package acyclicity

import anticipation.*
import denominative.*
import fulminate.*
import gossamer.*
import nomenclature.*
import prepositional.*
import rudiments.*
import spectacular.*
import symbolism.*

object Dot:
  case class Target
    ( directed: Boolean, dest: Name[Dot.Id] | Statement.Subgraph, link: Option[Target] )

  case class Property(key: Text, value: Text)

  // The DOT graph constructors: a directed or undirected graph, optionally strict (no duplicate
  // edges), and a subgraph statement. They were the top-level objects `Digraph`, `Graph` and
  // `Subgraph`; `Digraph` is now the name of a graph *value*.
  def digraph(id: Name[Dot.Id], statements: Statement*): Dot =
    Dot.Digraph(Some(id), false, statements*)

  def digraph(statements: Statement*): Dot = Dot.Digraph(None, false, statements*)

  def strictDigraph(id: Name[Dot.Id], statements: Statement*): Dot =
    Dot.Digraph(Some(id), true, statements*)

  def graph(id: Name[Dot.Id], statements: Statement*): Dot =
    Dot.Graph(Some(id), false, statements*)

  def strictGraph(id: Name[Dot.Id], statements: Statement*): Dot =
    Dot.Graph(Some(id), true, statements*)

  def subgraph(id: Name[Dot.Id], statements: Statement*): Statement.Subgraph =
    Statement.Subgraph(Some(id), statements*)

  def subgraph(statements: Statement*): Statement.Subgraph = Statement.Subgraph(None, statements*)

  // The DOT graph DSL is built from `Name[Dot.Id]` identifiers. An identifier acts
  // as an edge endpoint (`a -- b`, `a --> b`), an assignment left-hand side
  // (`a := b`) or a node declaration carrying attributes (`a("color" -> "red")`).
  extension (id: Name[Dot.Id])
    @targetName("joinTo")
    infix def -- (dest: Name[Dot.Id] | Statement.Subgraph): Statement.Edge =
      Statement.Edge(id, Target(false, dest, None))

    @targetName("mapTo")
    infix def --> (dest: Name[Dot.Id] | Statement.Subgraph): Statement.Edge =
      Statement.Edge(id, Target(true, dest, None))

    @targetName("assign")
    infix def := (id2: Name[Dot.Id]): Statement.Assignment = Statement.Assignment(id, id2)

    def apply(attributes: (Text, Text)*): Statement.Node =
      Statement.Node(id, attributes.map { (key, value) => Property(key, value) }*)

  enum Statement:
    case Node(id: Name[Dot.Id], attrs: Property*)
    case Edge(id: Name[Dot.Id], rhs: Target, attrs: Property*)
    case Assignment(id: Name[Dot.Id], id2: Name[Dot.Id])
    case Subgraph(id: Option[Name[Dot.Id]], statements: Statement*)

  def serialize(tokens: List[Text]): Text = Text.build:
    var level: Int = 0
    var end: Boolean = true

    def indent(): Unit = level += 1
    def outdent(): Unit = level -= 1
    def newline(): Unit = end = true

    def whitespace(): Unit =
      if end then
        append(t"\n")
        append(t"  "*level)
        end = false
      else
        append(t" ")

    tokens.each:
      case t""  => ()
      case t"," => append(t",")
      case t"{" => whitespace(); append(t"{"); indent(); newline()
      case t"}" => outdent(); whitespace(); append(t"}"); newline()
      case t"[" => whitespace(); append(t"[")
      case t"]" => whitespace(); append(t"]"); newline()
      case t";" => newline()
      case word => whitespace(); append(word)

  private def tokenize(graph: Dot | Target | Statement | Property): List[Text] = graph match
    case Property(key, value) => List(t"$key=\"$value\"")

    case Target(directed, dest, link) =>
      val operator = if directed then t"->" else t"--"

      val destTokens = (dest: @unchecked) match
        case subgraph: Statement.Subgraph => tokenize(subgraph)
        case id: Text                     => List(t"\"$id\"")

      val onward: List[Text] = link match
        case Some(target) => tokenize(target)
        case None         => List()

      List(operator) + destTokens + onward + List(t";")

    case Statement.Node(id, attrs*) =>
      // The attributes between brackets, with a comma between one and the next.
      val bracketed: List[Text] = attrs match
        case first :: more =>
          val others = more.bind(List(t",") + tokenize(_))
          List(t"[") + tokenize(first) + others + List(t"]")

        case _ =>
          List()

      List(t"\"${id: Text}\"") + bracketed + List(t";")

    case Statement.Edge(id, rhs, attrs*) =>
      List(t"\"${id: Text}\"") + tokenize(rhs)

    case Statement.Assignment(id, id2) =>
      List(t"\"${id: Text}\"", t"=", t"\"${id2: Text}\"", t";")

    case Statement.Subgraph(id, statements*) =>
      List(t"subgraph") + named(id) + List(t"{") + statements.bind(tokenize(_)) + List(t"}")

    case Dot.Graph(id, strict, statements*) =>
      val qualifier: List[Text] = if strict then List(t"strict") else List()
      val body = statements.bind(tokenize(_))

      qualifier + List(t"graph") + named(id) + List(t"{") + body + List(t"}")

    case Dot.Digraph(id, strict, statements*) =>
      val qualifier: List[Text] = if strict then List(t"strict") else List()
      val body = statements.bind(tokenize(_))

      qualifier + List(t"digraph") + named(id) + List(t"{") + body + List(t"}")

  // The name of a graph or a subgraph as a token, or nothing for one which has none.
  private def named(id: Option[Name[Dot.Id]]): List[Text] = id match
    case Some(name) => List(name: Text)
    case None       => List()

  // DotId → Dot.Id
  // The naming plane for GraphViz DOT identifiers: `Name[Dot.Id]` is used for node
  // identifiers, edge endpoints, assignment targets and (sub)graph names alike.
  object Id:
    inline given nominative: Dot.Id is Nominative under Dot.Identifier["a valid DOT identifier"] =
      !!

  sealed trait Id

  // DotIdentifier → Dot.Identifier
  // A name usable as a GraphViz DOT identifier. Because identifiers are always
  // emitted as double-quoted strings, the rule is permissive: any non-empty text
  // that contains neither a double-quote nor a newline (so it serializes safely
  // without escaping). The `description` type parameter is the phrasing used in
  // error messages.
  object Identifier
  extends Rule
    ( { description => m"must be $description" }, { (name, _) => dotIdentifierValid(name) } )

  sealed trait Identifier[description <: Label] extends Check[description]

enum Dot:
  case Graph(id: Option[Name[Dot.Id]], strict: Boolean, statements: Dot.Statement*)
  case Digraph(id: Option[Name[Dot.Id]], strict: Boolean, statements: Dot.Statement*)

  def serialize: Text = Dot.serialize(Dot.tokenize(this))

  def add(additions: Dot.Statement*): Dot = this match
    case Dot.Graph(id, strict, statements*)   => Dot.Graph(id, strict, statements*, additions*)
    case Dot.Digraph(id, strict, statements*) => Dot.Digraph(id, strict, statements*, additions*)
