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

import scala.annotation.*
import scala.language.dynamics

import anticipation.*
import contextual.*
import denominative.*
import gossamer.*
import murmuration.to
import prepositional.*
import rudiments.*
import vacuous.{Unset, or}

export xylophone.internal.{Attributes, Scope}

export Xml.{attribute, xmlns, unqualified}

extension (inline context: StringContext)
  transparent inline def x: Interpolation = interpolation[Xml](context)
  transparent inline def xp: Interpolation = interpolation[XPath](context)

// Panopticon optics over an XML element's children. `lens` navigates to the first
// child element with the given name — replacing it on update, or appending if
// absent — so `xml.lens(_.book.title = …)` works. `ordinalOptical` and `eachOptical`
// address the n-th, or every, child element of a node. All rebuild the element
// immutably; non-element nodes (text, comments) are preserved in place.
private def xmlNodes(xml: Xml): Array[Xml.Node]^{} = xml match
  case fragment: Xml.Fragment => Array.from(fragment.nodes)
  case node: Xml.Node         => Array(node)

private def firstNode(xml: Xml, fallback: Xml.Node): Xml.Node =
  val nodes = xmlNodes(xml)
  nodes.head.or(fallback)

private[xylophone] def replaceNamedChild(xml: Xml, name: String, value: Xml)(using Xml.Scope): Xml =
  xml match
  case parent @ Xml.Element(label, attributes, children) =>
    val replacement = xmlNodes(value)
    var done = false

    val replaced: Series[Xml.Node] = Series.build[Xml.Node]: buffer =>
      children.iterate: index =>
        children.at(index) match
          case element: Xml.Element if !done && parent.selects(element, name.tt) =>
            replacement.each(buffer.add(_))
            done = true

          case other =>
            buffer.add(other)

      if !done then replacement.each(buffer.add(_))

    Xml.Element(label, attributes, replaced.to[Array])

  case Xml.Fragment(node: Xml.Element) =>
    Xml.Fragment(Universal.cast[Xml.Node](replaceNamedChild(node, name, value)))

  case other =>
    other

private[xylophone] def updateChildElements(xml: Xml, select: Int => Boolean, lambda: Xml => Xml)
:   Xml =

  xml match
    case Xml.Element(label, attributes, children) =>
      var index = 0

      val out = children.remap:
        case element: Xml.Element =>
          val here = index
          index += 1
          if select(here) then firstNode(lambda(element), element) else element

        case other =>
          other

      Xml.Element(label, attributes, out)

    case Xml.Fragment(node: Xml.Element) =>
      Xml.Fragment(Universal.cast[Xml.Node](updateChildElements(node, select, lambda)))

    case other =>
      other

// How an `Optional` field reads a missing element or attribute, or a value its inner decoder
// rejects: lenient yields `Unset`, strict raises `Xml.Error`. Absence is lenient by default;
// faults are strict. XML has no null, so there is no nullity option.
package optionalityOptions:
  given strictXmlAbsence:  distillate.Decodable.Absence in Xml = distillate.Decodable.Absence(true)
  given lenientXmlAbsence: distillate.Decodable.Absence in Xml = distillate.Decodable.Absence(false)
  given strictXmlFaults:   distillate.Decodable.Fault in Xml   = distillate.Decodable.Fault(true)
  given lenientXmlFaults:  distillate.Decodable.Fault in Xml   = distillate.Decodable.Fault(false)

// Whether a parse treats a prefix with no binding as an error (the default) or as no namespace
// How two XML nodes or fragments are compared, other than as the content they are.
package equalities:
  // An element is its attributes in the order they are in, and the namespaces in scope where
  // it was read; and a fragment of one node is not that node.
  given representationalXmlEquality: Xml is Discernible =
    Discernible.by[Xml]: xml => Xml.shape(xml, false)

package namespaceOptions:
  inline given strictNamespaces: Xml.Namespacing = Xml.Namespacing.Strict
  inline given lenientNamespaces: Xml.Namespacing = Xml.Namespacing.Lenient

// The schema a parse validates against. `Freeform` admits any element, attribute and the five
// predefined entities, and is the usual choice when no XSD is in play.
package xmlSchemas:
  given freeformXmlSchema: XmlSchema = XmlSchema.Freeform

package formatting:
  given compactXmlFormatting: Xml.Formatting = Xml.Formatting(Unset, trailingNewline = false)

  given indentedXmlFormatting: Xml.Formatting =
    Xml.Formatting(t"  ", trailingNewline = true)
