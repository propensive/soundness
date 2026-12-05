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

import scala.collection.immutable.Seq
import scala.quoted.Quotes

import anticipation.*
import denominative.*
import fulminate.*
import gigantism.*
import gossamer.*
import prepositional.*
import rudiments.*
import vacuous.*

// Compile-time navigation for schema-typed `Tel` values. A `Tel of P from R`
// carries a phantom *position* (`Topic = P`, a Scala model type) within a *root
// schema* (`Origin = R`). The `Dynamic` methods on `Tel` are `transparent inline`
// and delegate here: when the receiver's position is bound and the field name is a
// literal, the macro looks the field up in `P`'s structure and yields a `Tel of
// <field-type> from R`; otherwise it falls back to the plain
// (`Dynamical`-gated) runtime access. Mirrors `jacinta.internal`.
object Stratiform:

  // Whether two types refer to the same definition.
  private def alike(left: Type, right: Type)(using Quotes): Boolean =
    left.symbol.lay(false)(symbol => right.symbol.lay(false)(_ == symbol))

  private def refinements(tpe: Type)(using Quotes): scala.collection.immutable.Map[Text, Type] =
    tpe.dealias match
      case Type.Refinement(parent, name, member) => refinements(parent).updated(name, member)
      case Type.Intersection(left, right)        => refinements(left) ++ refinements(right)
      case _                                     => scala.collection.immutable.Map()

  // A selection from a `Tel`, as the `Tel of <position> from <root>` which it is.
  private def located(selection: Term of Tel, position: Type, root: Type)(using Quotes)
  :   Term of (? <: Tel) =

    Type.Refinement(Type.Refinement(Type[Tel], t"Topic", position), t"Origin", root)
    . absolve match
      case '[type result <: Tel; result] => '{$selection.asInstanceOf[result]}

  // The single ordered-collection element type of `tpe`, if it is one.
  private def elementType(tpe: Type)(using Quotes): Optional[Type] =
    def array(constructor: Type): Boolean =
      Symbol.Class.named(t"scala.Array").lay(false): array =>
        constructor.symbol.lay(false)(_ == array)

    // The opaque prelude `List`/`Sequence` don't conform to `Seq`, so match their
    // type constructors by symbol as well.
    tpe.dealias match
      case Type.Applied(constructor, element)
      if tpe <:< Type[Seq[Any]] || array(constructor) ||
        alike(constructor, Type[proscenium.List[Any]]) ||
        alike(constructor, Type[proscenium.Sequence[Any]]) =>
        element

      case _ =>
        Unset

  // Reads `Topic` (position) and `Origin` (root) from a receiver, if present.
  private def receiver(self: Term of Tel)(using Quotes): Optional[(Type, Type)] =
    val members = refinements(self.tpe.widen).to(Map)

    members.at(t"Topic").let: position => (position, members.at(t"Origin").or(position))

  // The type of a field of the record at a schema position.
  private def fieldType(position: Type, name: String)(using Quotes): Type =
    position.classSymbol.let: classSymbol =>
      List.iterator(classSymbol.fields).find(_.name.s == name).getOrElse(Unset)

    . let(position.memberType(_))
    . or(halt(m"the schema position ${position.show} has no field $name"))

  // Plain (unverified) access is gated on the enabler, which is resolved at the call site.
  private def ungated()(using Quotes): Unit =
    if Term.summon[(? >: Tel) is Dynamical].absent then halt:
      m"""
        dynamic field access on an unverified `Tel` requires `import dynamicAccess.dynamicTel`
        or a `dynamically[Tel]:` block (or verify the value against a schema first)
      """

  def select(self: Term of Tel, field: Term of String)(using Quotes): Term of (? <: Tel) =
    def plain: Term of Tel =
      ungated()
      '{$self.selectField($field)}

    receiver(self).lay[Term of (? <: Tel)](plain): (position, root) =>
      field.value.lay[Term of (? <: Tel)](plain): name =>
        located('{$self.selectField(${Term(name)})}, fieldType(position, name), root)

  def applied(self: Term of Tel, field: Term of String, idx: Term of Int)(using Quotes)
  :   Term of (? <: Tel) =

    def plain: Term of Tel =
      ungated()
      '{$self.selectFieldIndex($field, $idx)}

    receiver(self).lay[Term of (? <: Tel)](plain): (position, root) =>
      field.value.lay[Term of (? <: Tel)](plain): name =>
        val element = elementType(fieldType(position, name)).or:
          halt(m"the field $name of ${position.show} is not an indexable collection")

        located('{$self.selectRepeatedField(${Term(name)}, $idx)}, element, root)
