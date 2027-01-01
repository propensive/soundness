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
package proscenium

import scala.compiletime

export Predef.runtimeChecked as absolve
export scala.reflect.{ClassTag, Typeable}
export scala.collection.immutable.{TreeSet, TreeMap}

// Not an `export`: from Scala 3.10.2 an exported object is a `val` of the package, initialized
// with it, so the export loaded `TrieMap`'s companion in every program. Scala.js cannot link
// that: its library has no `MainNode`, `INodeBase`, `BasicNode` or `Gen`, the parts of `TrieMap`
// which are written in Java. An inline method reaches the companion only where it is used.
type TrieMap[key, value] = scala.collection.concurrent.TrieMap[key, value]
inline def TrieMap: scala.collection.concurrent.TrieMap.type = scala.collection.concurrent.TrieMap

export Predef
. { nn, identity, summon, charWrapper, $conforms, ArrowAssoc, intWrapper, longWrapper,
    shortWrapper, byteWrapper, valueOf, doubleWrapper, floatWrapper, locally, is,
    refArrayOps, genericArrayOps, byteArrayOps, shortArrayOps, intArrayOps, longArrayOps,
    floatArrayOps, doubleArrayOps, charArrayOps, booleanArrayOps, unitArrayOps,
    `???`, assert }

// `Predef.augmentString` is not among them: it would give every string the standard library's
// operations on a collection of characters, several of which throw, and `-Zbare-string` cannot
// tell an exported view from any other. They are reached through `stdlib`, as the operations of
// the standard library are for every other collection. One of them is total, and is how a literal
// of several lines is written.
extension (string: String)
  inline def stdlib: scala.collection.StringOps = scala.Predef.augmentString(string)
  def stripMargin: String = scala.Predef.augmentString(string).stripMargin

// `Predef.classOf` is a compiler intrinsic only when its call carries a concrete class type:
// through an export forwarder, the type argument is the forwarder's own (erased) type parameter,
// so every call yielded `Class[Object]` at runtime. This inline version summons the class token
// at each call site instead (where the type argument is concrete).
inline def classOf[T](using tag: scala.reflect.ClassTag[T]): Class[T] =
  Universal.cast[Class[T]](tag.runtimeClass)

// The class a value is an instance of. Under `-Zbare-any` a value has no `getClass` member, so
// that the name is not on every type; this is the one way to ask, and inlines to that call.
inline def runtimeClass[value](value: value): Class[? <: value] = scala.Universal.getClass(value)

// The way to the universal members of `Any` and `AnyRef`, which `-Zbare-any` hides from every type:
// `Universal.toString(value)`, `Universal.eq(left, right)`, `Universal.synchronized(lock)(body)`.
export scala.{Primitive, Universal}

export scala.util.control.NonFatal

export scala.util.boundary, boundary.break

export scala.jdk.CollectionConverters
. { IteratorHasAsScala, ListHasAsScala, MapHasAsScala, SeqHasAsJava, MapHasAsJava,
    EnumerationHasAsScala }

export scala.annotation
. { tailrec, implicitNotFound as missingContext, targetName, switch, StaticAnnotation }

export scala.annotation.unchecked.{uncheckedVariance, uncheckedCaptures, uncheckedStable}

export scala.DummyImplicit as Void

export Conversion.into

type Nat = Int & Singleton
type Label = String & Singleton

// Marks a top-level definition (a module, an extension method, …) that is
// deliberately *not* re-exported into the `soundness` umbrella — typically because
// its simple name clashes with another component's in that package, or it is a
// compile-time/internal helper reached via the component's own import. Consequent's
// L4/L5 export rules read this annotation and skip the annotated
// definition.
final class unexported() extends StaticAnnotation

@targetName("partialFn")
infix type ~> [-domain, +range] = PartialFunction[domain, range]

// A given of this type is selected for `result` and, on selection, has its
// `NotGiven[prohibited]` resolved at the use site, so
// `given choice: Choice prohibits Policy = …` reads as the guard it is. The
// arrow is pure so that an ordinary object can hold the given as a field.
infix type prohibits[result, prohibited] = scala.util.NotGiven[prohibited] ?-> result

export scala.EmptyTuple as Zero

object Mono:
  inline def apply[value](value: value): Mono[value] = value *: Zero

type Mono[value] = value *: Zero

transparent inline def infer[context]: context = compiletime.summonInline[context]

// Upstream #24728 made `->` an inline method in `scala.Predef`, ending its availability via
// implicit search under `-Yno-predef`; provide it in the house prelude instead.
extension [left](left: left) inline infix def -> [right](right: right): (left, right) =
  (left, right)

transparent inline def provide[context](using erased void: Void)[result]
  ( inline lambda: context ?=> result )
:   result =

  lambda(using infer[context])

extension [value](inline subject: value)
  // A `match` on the value whose cases are reached by a perfect hash of their constants:
  // see `Switchable`.
  inline def switch[result](inline cases: PartialFunction[value, result]^): result =
    ${Switchable.expand[value, result]('subject, 'cases)}
