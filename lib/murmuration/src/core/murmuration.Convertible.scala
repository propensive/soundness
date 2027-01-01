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
┃    Soundness, version 0.63.0.                                                                    ┃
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
package murmuration

import scala.collection.immutable.IndexedSeq
import scala.reflect.ClassTag

import prepositional.*

// Conversion to a *requested shape*: `Form` names the target — a proper type (`Text`) or an
// unapplied constructor (`Map`, `List`) — and `Result` the fully-applied result implicit search
// derives for it. It is driven by the kind-polymorphic `to` extension: `pairs.to[Map]` yields a
// `Map[key, value]`, `chars.to[Text]` a `Text`. `Form` is declared `<: AnyKind` so one method
// serves both kinds, uniformly, unlike the stdlib's `Factory`-taking `to`.
object Convertible:
  given string: [self] => (traversable: self is Traversable by Char)
  =>  self is Convertible in String to String =
    self =>
      val builder = java.lang.StringBuilder()
      traversable.traverse(self).each(builder.append(_))
      String(builder)

  given list: [self] => (traversable: self is Traversable)
  =>  self is Convertible in List to List[traversable.Operand] =
    self => List.build[traversable.Operand]: list => traversable.traverse(self).each(list.add(_))

  // A chain which retains capabilities, converted while they are live: the instance above is for
  // a `self` which is a type parameter, and a chain of such a type would be boxed. The list
  // made retains nothing, since every cell has been evaluated to fill it.
  given chainList: [element, retained^]
  =>  (Chain[element]^{retained}) is Convertible in List to List[element] =
    chain => List.build[element]: list => Iterator.over(chain).each(list.add(_))

  // Filled in place through `Set.build`, by the `Discernible` found for the elements, and in
  // the table their `Map.Shape` chooses: an unboxed one for a set of `Int`s, say.
  //
  // The shape is summoned when the given is inlined, and is not a parameter of it. A shape is
  // chosen by the element type, so a search for one has to settle that type, and it is made
  // while `to`, which is transparent, is still working out its result: as a parameter, it
  // left `to[Set]` of a sequence whose element type is a union with no type the compiler
  // could state for its result. By the time the given is inlined, every type is decided.
  inline given set: [self]
  =>  ( traversable: self is Traversable )
  =>  ( discernible: traversable.Operand is Discernible )
  =>  self is Convertible in Set to Set[traversable.Operand] =
    gathered[self, traversable.Operand]
      ( traversable,
        discernible,
        scala.compiletime.summonInline[Map.Shape[traversable.Operand, Any]] )

  def gathered[self, element]
    ( traversable:  self is Traversable by element,
      discernible:  element is Discernible,
      shape:        Map.Shape[element, Any] )
  :   self is Convertible in Set to Set[element] =

    self =>
      given element is Discernible = discernible
      given Map.Shape[element, Any] = shape

      Set.build[element]: set => traversable.traverse(self).each(set.add(_))

  given sequence: [self] => (traversable: self is Traversable)
  =>  self is Convertible in Sequence to Sequence[traversable.Operand] =
    self =>
      Sequence.build[traversable.Operand]: buffer =>
        traversable.traverse(self).each(buffer.add(_))

  given indexedSeq: [self] => (traversable: self is Traversable)
  =>  self is Convertible in IndexedSeq to IndexedSeq[traversable.Operand] =
    self =>
      val sequence = Sequence.build[traversable.Operand]: buffer =>
        traversable.traverse(self).each(buffer.add(_))

      sequence.stdlib

  given chain: [self] => (traversable: self is Traversable)
  =>  self is Convertible in Chain to Chain[traversable.Operand] =
    // [construction-fresh] the iterator is made here and held by this chain alone, which reads
    // each element from it once and remembers it, so nothing else can observe it advance
    self => scala.caps.unsafe.unsafeAssumePure(traversable.traverse(self).chain)

  // Filled in place through `Map.build`, so five entries or more become a flat hash table
  // rather than a persistent tree; a later pair with the same key replaces an earlier one.
  // The keys' `Discernible` is sought after the traversal, which is what decides `key`, and
  // the `Map.Shape` when the given is inlined, as the set's is, so that it is found for the
  // types the map will really have.
  inline given map: [self, key, value]
  =>  ( traversable: self is Traversable by (key, value) )
  =>  ( discernible: key is Discernible )
  =>  self is Convertible in Map to Map[key, value] =
    filled[self, key, value]
      ( traversable, discernible, scala.compiletime.summonInline[Map.Shape[key, value]] )

  def filled[self, key, value]
    ( traversable:  self is Traversable by (key, value),
      discernible:  key is Discernible,
      shape:        Map.Shape[key, value] )
  :   self is Convertible in Map to Map[key, value] =

    self =>
      given key is Discernible = discernible
      given Map.Shape[key, value] = shape

      Map.build[key, value]: map =>
        traversable.traverse(self).each: pair => map(pair(0)) = pair(1)

  given ledger: [self, key, value]
  =>  ( traversable: self is Traversable by (key, value), discernible: key is Discernible )
  =>  self is Convertible in Ledger to Ledger[key, value] =
    self =>
      Ledger.build[key, value]: ledger =>
        traversable.traverse(self).each: pair => ledger(pair(0)) = pair(1)

  // The Java boundary: `xs.to[java.util.List]` builds the platform collection directly from
  // the traversal, so native collections cross into Java APIs with no stdlib bridge at the
  // call site. The result is a fresh, mutable `ArrayList` — the natural currency of Java
  // APIs — which the receiving API owns outright.
  given javaList: [self] => (traversable: self is Traversable)
  =>  self is Convertible in java.util.List to java.util.List[traversable.Operand] =
    self =>
      val list = java.util.ArrayList[traversable.Operand]()
      traversable.traverse(self).each(list.add(_))
      list

  // `xs.to[Array]` yields the frozen form, `Array[element]^{}`: the built array is fresh,
  // so no writer survives its construction.
  given frozenArray: [self]
  =>  ( traversable: self is Traversable )
  =>  ( tag: ClassTag[traversable.Operand] )
  =>  self is Convertible in Array to (Array[traversable.Operand]^{}) =
    self =>
      given ClassTag[traversable.Operand] = tag
      Array.gather[traversable.Operand]: array => traversable.traverse(self).each(array.add(_))

trait Convertible extends Typeclass.Pure, Resultant:
  type Form <: AnyKind
  def convert(self: Self): Result
