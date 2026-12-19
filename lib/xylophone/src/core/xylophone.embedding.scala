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
package xylophone

import scala.quoted.Quotes

import anticipation.*
import contingency.*
import fulminate.*
import gigantism.*
import gossamer.*
import hellenism.*
import denominative.*
import murmuration.{bind, to}
import rudiments.*
import prepositional.*
import turbulence.*
import vacuous.*

// An XML document which is known as its reader is compiled, as the code which constructs the
// value it describes: `cp"/plays.xml".embed[List[Play] in Xml]` is the list itself, written
// out, in whatever calls it, and nothing of the document, nor anything which reads XML, is in
// what is compiled.
//
// How a type is followed through a document is `Embeddable.Structural`'s to say, for every
// format; here a document is only read as what that follows. The document is its root element,
// whose own name is not asked for. An element is its attributes and then its child elements,
// each under its name, so that a field is either, and a field which is a list is every child
// of its name, as it is where XML is decoded as a program runs. An element which has neither
// is its text; one which has text besides has it as a part without a name, which is the first
// field of a case class. Text which is only space between elements is passed over, as are
// comments, processing instructions and the declarations before the root.
//
// It is the names as they are written which are followed: a prefix is part of a name, and no
// namespace is resolved; nor is any annotation of a field read, to rename it or to say that
// it is an attribute.
object embedding:
  import Embeddable.Datum
  import Xml.Shape

  val embeddable: Xml is Embeddable = new Embeddable.Structural:
    type Self = Xml

    def datum(content: Text, locus: Text)(using Quotes): Datum =
      val shape: Shape =
        abortive:
          given XmlSchema = XmlSchema.Freeform
          Xml.shape(content.read[Xml], true)

      root(shape).or(halt(m"$locus has no root element"))

  private def root(shape: Shape): Optional[Datum] = shape match
    case tagged: Shape.Tagged  => read(tagged)
    case Shape.Several(nodes)  => first(nodes.bind { node => root(node).lay(Nil)(List(_)) })
    case _                     => Unset

  private def first(roots: List[Datum]): Optional[Datum] = roots match
    case root :: _ => root
    case Nil       => Unset

  private def read(element: Shape.Tagged): Datum =
    val attributes: List[(Text, Datum)] =
      element.attributes.to[List].map { (name, value) => (name, Datum.Words(value)) }

    val children: List[(Text, Datum)] = element.children.bind:
      case child: Shape.Tagged => List((child.label, read(child)))
      case _                   => Nil

    val text: Text =
      element.children.bind:
        case Shape.Words(text)    => List(text)
        case Shape.Verbatim(text) => List(text)
        case _                    => Nil

      . join

    if attributes.nil && children.nil then Datum.Words(text)
    else if text.trim.nil then Datum.Entries(Nil, List(attributes, children).bind { part => part })
    else Datum.Entries(List(Datum.Words(text)), List(attributes, children).bind { part => part })
