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

import scala.annotation.targetName
import scala.language.dynamics

import anticipation.*
import denominative.*
import gossamer.*
import prepositional.*
import rudiments.*
import stenography.*
import vacuous.*

import gossamer.collationComparable, gossamer.collations.codepointCollation
import murmuration.to
import rudiments.sortingAlgorithms.timsort

object Foreign extends prophesy.Completable:
  // A foreign expression: a reference to a named foreign value, a member selection (recording the
  // `owner` foreign type it is selected from, which backends needing that type's layout — e.g. the
  // native evaluator — use, while self-describing backends like JSON ignore it), a function
  // application, an indexed access into an array-typed value, a literal operand, a new value
  // of a foreign type made by its constructor, or a record of named values.
  enum Expression:
    case Reference(name: Text)
    case Select(target: Expression, member: Text, owner: Text)
    case Apply(target: Expression, arguments: scala.collection.immutable.List[Expression])
    case Index(target: Expression, index: Expression)
    case Literal(value: Any)
    case Construct(name: Text, arguments: scala.collection.immutable.List[Expression])

    case Record
      ( names:  scala.collection.immutable.List[Text],
        values: scala.collection.immutable.List[Expression] )

  // A foreign type: a named type, a union of alternatives, or a generic application such as a
  // TypeScript `Map<number, string>` or a C pointer `T*`.
  enum Type derives Discernible:
    case Named(name: Text)
    case Union(members: List[Type])
    case Applied(constructor: Text, arguments: List[Type])

    def text: Text = this match
      case Named(name)         => name
      case Union(members)      => members.map(_.text).join("|")
      case Applied(name, args) => t"$name<${args.map(_.text).join(", ")}>"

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

    // A completion engine gives the receiver as the stock API has it.
    val members = Xenophile.refinements(gigantism.Type(receiver)).to(Map)

    members("Topic").lay(Nil): topicRepr =>
      members("Origin").lay(Nil): originRepr =>
        members("Locus").lay(Nil): locusRepr =>
          (topicRepr.dealias, locusRepr.dealias) match
            case (gigantism.Type.Constant(topic: String), gigantism.Type.Constant(locus: String)) =>
              Xenophile.definitions(originRepr, locus)(topic).lay(Nil): prototypes =>
                prototypes.to[List].order(_(0)).map: (name, prototype) =>
                  // The `Optional` parameter list is bound to a typed local before it is read
                  // (`wildApprox`).
                  val declared: Optional[List[Foreign.Type]] = prototype.parameters

                  val kind = declared.lay(prophesy.Completion.Kind.Term): _ =>
                    prophesy.Completion.Kind.Method

                  val result: Text = prototype.result.text

                  val signature = declared.lay(result): parameters =>
                    val rendered: Text = parameters.map(_.text).join(", ")
                    t"($rendered): $result"

                  prophesy.Completion(name, kind, Syntax.Symbolic(signature))

            case _ =>
              Nil

  // The three which follow are written by a compiler of whole scripts, such as Querencia's,
  // in which a navigation is made where it is written, and not when it is called.
  //
  // A navigation is not an inline parameter of these, though it is read as a tree: the
  // compiler copies the tree of an inline argument, and the names bound in a copy cannot be
  // traced to what they stand for.
  //
  // A navigation made for its effect.
  inline def perform(foreign: Foreign): Unit = ${Xenophile.invoke[Unit]('foreign)}

  // A navigation made once, as a foreign value which holds what it yielded.
  transparent inline def hold(foreign: Foreign): Foreign = ${Xenophile.held('foreign)}

  // A foreign value which was held, as the foreign type of the navigation which made it. A
  // value bound in a quote has a type which was settled before the navigation had a foreign
  // type, and so says nothing of it. The navigation is given again here, for its type alone:
  // it is not made.
  transparent inline def recall(held: Foreign)(inline shape: Foreign): Foreign =
    ${Xenophile.recalled('held, 'shape)}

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

  // The same by an `Ordinal`, so that the first element is `Prim`, and a traversal by ordinals
  // needs no conversion.
  @targetName("applyOrdinal")
  transparent inline def apply(index: Ordinal): Foreign = ${Xenophile.index('this, '{index.n0})}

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

  // A foreign value as one of a type its own type allows it to be: one of the alternatives
  // of a union, or a type which inherits from one of them. Nothing checks that the value is
  // of that type when the program runs, any more than the foreign platform would. A value
  // which may be absent may be absent still.
  transparent inline def narrow[name <: Label]: Foreign = ${Xenophile.narrowed[name]('this)}

  // The five which follow are for a foreign value which may be absent: one whose type the
  // definitions make nullable, which is the foreign type `Optional[…]` of the type it is
  // when it is present. They are what an `Optional` has, and are members for the reason the
  // three for a promise are. Such a value has no members of its foreign type until one of
  // these says what is done when it is absent.

  // Whether the value is present, as a foreign boolean.
  transparent inline def present: Foreign = ${Xenophile.presence('this, false)}
  transparent inline def absent: Foreign = ${Xenophile.presence('this, true)}

  // The value, or another where it is absent.
  transparent inline def or(inline default: Any): Foreign =
    ${Xenophile.otherwise('this, 'default)}

  // What a function makes of the value, where it is present: one which may be absent itself.
  transparent inline def let[parameter](inline lambda: parameter => Any): Foreign =
    ${Xenophile.bound[parameter]('this, 'lambda)}

  // What a function makes of the value, or another value where it is absent.
  transparent inline def lay[parameter](inline default: Any)(inline lambda: parameter => Any)
  :   Foreign =

    ${Xenophile.laid[parameter]('this, 'default, 'lambda)}

  // The three which follow are for a foreign promise. They are members, and not extensions as
  // `call` is, because a name which is not a member of a `Dynamic` is taken for a member of
  // the foreign value unless an extension of that name is in scope, and these are common
  // names to bring into every scope. A foreign member of one of these names is reached with
  // `applyDynamic`.

  // What a foreign promise settles as, held as a foreign value of the type the definitions
  // say that is; `call` reads it as a Scala value. It may be written only where the platform
  // can wait, which in JavaScript is in a `promise` block, and not in a function within one.
  transparent inline def await(): Foreign = ${Xenophile.await('this)}

  // A promise of what a function makes of the value this promise settles as: the function is
  // called with it when it does. Where the function yields a promise itself, the promise is of
  // what that one settles as, as it is for the `then` of a JavaScript promise, which this is.
  // Like any navigation, it is made when it is called, or passed to a call which is.
  transparent inline def map[parameter](inline lambda: parameter => Any): Foreign =
    ${Xenophile.chained[parameter]('this, 'lambda, false)}

  // A promise of the value this promise settles as, or, should it fail, of what a function
  // makes of the failure.
  transparent inline def recover[parameter](inline lambda: parameter => Any): Foreign =
    ${Xenophile.chained[parameter]('this, 'lambda, true)}
