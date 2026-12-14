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
package xenophile

import scala.language.dynamics

import anticipation.*
import gossamer.*
import prepositional.*
import rudiments.*
import stenography.*
import vacuous.*
import rudiments.sortingAlgorithms.timsort
import murmuration.to

object Foreign extends prophesy.Completable:
  // A foreign expression: a reference to a named foreign value, a member selection (recording the
  // `owner` foreign type it is selected from, which backends needing that type's layout — e.g. the
  // native evaluator — use, while self-describing backends like JSON ignore it), a function
  // application, an indexed access into an array-typed value, or a literal operand.
  enum Expression:
    case Reference(name: Text)
    case Select(target: Expression, member: Text, owner: Text)
    case Apply(target: Expression, arguments: scala.collection.immutable.List[Expression])
    case Index(target: Expression, index: Expression)
    case Literal(value: Any)

  // A foreign type: a named type, a union of alternatives, or a generic application such as a
  // TypeScript `Map<number, string>` or a C pointer `T*`.
  enum Type derives Discernible:
    case Named(name: Text)
    case Union(members: List[Type])
    case Applied(constructor: Text, arguments: List[Type])

    def text: Text = this match
      case Named(name)         => name
      case Union(members)      => members.map(_.text).join(t"|")
      case Applied(name, args) => t"$name<${args.map(_.text).join(t", ")}>"

  def make(tree: Expression): Foreign = new Foreign:
    def expr: Expression = tree

  transparent inline def apply[name <: Label, origin]: Foreign = ${Xenophile.root[name, origin]}

  // Dynamic tab completions, invoked reflectively through `Completable` by a completion engine
  // (such as Harlequin's): the members of the receiver's foreign type, enumerated from the
  // definitions resource its `Locus` refinement records. A receiver with a compound topic (a
  // union), or one whose root recorded no `Locus`, offers nothing.
  def completions(using quotes: scala.quoted.Quotes)
    ( receiver: quotes.reflect.TypeRepr, prefix: Text )
  :   List[prophesy.Completion] =

    import quotes.reflect.*

    // A completion engine gives the receiver as the stock API has it.
    val members = Xenophile.refinements(gigantism.Type(receiver)).to(Map)

    members(t"Topic").lay(Nil): topicRepr =>
      members(t"Origin").lay(Nil): originRepr =>
        members(t"Locus").lay(Nil): locusRepr =>
          (topicRepr.dealias, locusRepr.dealias) match
            case (gigantism.Type.Constant(topic: String), gigantism.Type.Constant(locus: String)) =>
              Xenophile.definitions(originRepr, locus.tt)(topic.tt).lay(Nil): prototypes =>
                prototypes.to[List].order(_(0).s).map: (name, prototype) =>
                  // The `Optional` parameter list is bound to a typed local before it is read
                  // (`wildApprox`).
                  val declared: Optional[List[Foreign.Type]] = prototype.parameters

                  val kind = declared.lay(prophesy.Completion.Kind.Term): _ =>
                    prophesy.Completion.Kind.Method

                  val result: Text = prototype.result.text

                  val signature = declared.lay(result): parameters =>
                    val rendered: Text = parameters.map(_.text).join(t", ")
                    t"($rendered): $result"

                  prophesy.Completion(name, kind, Syntax.Symbolic(signature))

            case _ =>
              Nil

  // A Scala value with an `Interoperable` instance converts into a `Foreign` literal carrying the
  // value verbatim; the foreign type is the instance's `Topic`.
  given converter: [value, ecosystem <: Ecosystem]
  =>  ( interoperable: value is Interoperable in ecosystem )
  =>  Conversion[value, Foreign of interoperable.Topic from ecosystem] =
    instance =>
      val literal = Expression.Literal(instance)
      Universal.cast[Foreign of interoperable.Topic from ecosystem](Foreign.make(literal))

trait Foreign extends Dynamic, Topical, Original:
  def expr: Foreign.Expression

  transparent inline def selectDynamic(field: String): Foreign =
    ${Xenophile.select('this, 'field)}

  // Indexes into an array-typed foreign value (a `sequence`/`FrozenArray`/`Array`/`list`),
  // returning a `Foreign` of the element type. This is a real `apply` (taking precedence over
  // `Dynamic`), so `array(0)` resolves here; the macro rejects indexing a non-array foreign type.
  transparent inline def apply(index: Int): Foreign = ${Xenophile.index('this, 'index)}

  // An argument is a `Foreign`, or a Scala value with an `Interoperable` instance for this
  // receiver's source language, which the macro converts to a `Foreign` literal; it then checks
  // each argument's foreign type against the declared parameter type. The arguments are typed
  // only as values, and not as `Foreign from Origin` with a conversion at the call site, so
  // that a call can be written on a receiver whose type does not yet say where it is from: the
  // result of an earlier step, in a quote.
  transparent inline def applyDynamic(field: String)(inline arguments: Any*): Foreign =
    ${Xenophile.applied('this, 'field, 'arguments)}

  // Assigns to an attribute of a foreign value, at once: unlike a navigation, which is made
  // when it is called, an assignment yields nothing to call. The value is a `Foreign`, a
  // Scala value with an `Interoperable` instance, or a function, as an argument may be.
  inline def updateDynamic(field: String)(inline value: Any): Unit =
    ${Xenophile.update('this, 'field, 'value)}
