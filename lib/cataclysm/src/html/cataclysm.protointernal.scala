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
package cataclysm

import scala.quoted.Quotes

import anticipation.*
import contingency.*
import fulminate.*
import gigantism.*
import gossamer.*
import hellenism.*
import prepositional.*
import rudiments.*
import vacuous.*

// Compile-time machinery behind `Styles` and the `cssBindings.checkedBinding` given. A
// `Styles` marker carries a stylesheet's classpath path as its `Locus` type; the
// resource is read and parsed during macro expansion (cached per path), and a
// requested name is checked against the stylesheet's class and id names.
private[cataclysm] object protointernal:
  private val cache: scala.collection.mutable.HashMap[Text, (Set[Text], Set[Text])] =
    scala.collection.mutable.HashMap()

  // Every `type X = …` member of a (possibly nested) refinement type, as a map.
  private def refinements(tpe: Type)(using Quotes): Map[Text, Type] = tpe.dealias match
    case Type.Refinement(parent, name, member) => Map.define(refinements(parent), name, member)
    case Type.Intersection(left, right)        => Map.concat(refinements(left), refinements(right))
    case _                                     => Map()

  private def members(term: Term)(using Quotes): Map[Text, Type] =
    Map.concat(refinements(term.tpe), refinements(term.tpe.widen))

  // The path of the `Styles` stylesheet in scope, read from its `Locus` type.
  private def stylesPath(using Quotes): Text =
    val styles = Term.summon[Styles].or:
      halt(m"no stylesheet is in scope; add a `given Styles at \"/path\"`")

    members(styles).at(t"Locus").or(halt(m"the stylesheet carries no path")) match
      case Type.Constant(path: String) => path.tt
      case _                           => halt(m"the stylesheet path is not a string literal")

  private def references(path: Text)(using Quotes): (Set[Text], Set[Text]) =
    cache.getOrElseUpdate(path, parseResource(path))

  private def parseResource(path: Text)(using Quotes): (Set[Text], Set[Text]) =
    val stream = Optional(getClass.getResourceAsStream(path.s)).or:
      halt(m"could not read the stylesheet at $path on the classpath")

    val content = scala.io.Source.fromInputStream(stream).mkString.tt

    val css = safely(CssParser.parse(Chain(content), true)).or:
      halt(m"could not parse the stylesheet at $path")

    // Upcast the typed names to `Text` for comparison against the requested name.
    (css.classes.map(identity[Text]), css.ids.map(identity[Text]))

  // Decide whether `name` is a class or an id in the in-scope stylesheet, or halt.
  def attributeFor[name <: Label: Lucid](using Quotes): Term of Text =
    // Capture checking can wrap the instantiated `name` in `@caps.internal.inferred`
    // `AnnotatedType`s; strip annotations (and dealias) before the structural match.
    def strip(tpe: Type): Type = tpe.dealias match
      case Type.Annotated(parent) => strip(parent)
      case other                  => other

    val target = strip(Type[name]) match
      case Type.Constant(value: String) => value.tt
      case _                            => halt(m"the class or id name must be a string literal")

    val (classes, ids) = references(stylesPath)

    val attribute =
      if classes.has(target) && ids.has(target)
      then halt(m"$target is both a class and an id in the stylesheet; rename one")
      else if classes.has(target) then "class"
      else if ids.has(target) then "id"
      else halt(m"$target is not a class or id in the stylesheet")

    '{${Term(attribute)}.tt}

  // Lift a `cp"…"` resource's `Locus` path into a `Styles` marker carrying it.
  def styles(resource: Term of Resource)(using Quotes): Term of Styles =
    val locus = members(resource).at(t"Locus").or:
      halt(m"the resource carries no path (it has no `Locus`)")

    Type.Refinement(Type[Styles], "Locus".tt, locus).absolve match
      case '[type result <: Styles; result] => '{(new Styles {}).asInstanceOf[result]}
