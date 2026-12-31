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
package inscription

import proscenium.*

// EXPERIMENT (branch `tuple-literals`): a collection written as a tuple where its type is
// expected —
//     val ages: Map[Text, Int] = (t"Lear" -> 80, t"Kent" -> 48)
//     val none: List[Int] = ()
// Each collection's companion gives a conversion from any tuple, and one from `()`. A
// conversion is a class here whose `apply` is an inline macro: the compiler finds the given,
// applies it, and inlines the application, so the macro runs where the tuple is written. The
// inliner binds the tuple to a value first, and the macro reads the definition of that value
// to see what was written: which elements are literals, and where each one is.
//
// The elements are taken from the tuple by their places, never copied from the source, so
// each is evaluated once. An element which is not of the element type is converted to it: a
// literal number widened, or a conversion in scope applied (so a tuple in a tuple is a
// collection in a collection). A map whose keys are all literals is laid out as `Map.fixed`
// lays one out.
//
// `apply` is transparent, so the application is expanded as it is typed, and the capture
// checker, which runs before any other inlining, checks what it expands to: the collection's
// own constructor applied to the tuple's elements, with no cast between them.
// It is in a package of its own because an inline method defined where `List` and the rest
// are seen through — anywhere in `proscenium` — has its expansion cast back to the opaque
// type, and that cast would hide from the capture checker what the elements capture.
object Written:
  // Part of a conversion's result, and invariant: a covariant `List[element]` alone would
  // have the element type inferred as `Nothing`, as the least type which fits.
  type Exactly[element]

  // A collection as one whose element type is exactly this: the one cast, in a method whose
  // signature says that the collection it returns is the one it is given, so that whatever
  // the collection's elements capture is checked where it is made.
  def exact[collection, element](collection: collection): collection & Exactly[element] =
    Universal.cast[collection & Exactly[element]](collection)

  final class ToList[element, tuple <: NonEmptyTuple]
  extends Conversion[tuple, List[element] & Populated & Exactly[element]]:
    transparent inline def apply(tuple: tuple): List[element] & Populated & Exactly[element] =
      ${Writing.list[element, tuple]('tuple)}

  final class ToSequence[element, tuple <: NonEmptyTuple]
  extends Conversion[tuple, Sequence[element] & Exactly[element]]:
    transparent inline def apply(tuple: tuple): Sequence[element] & Exactly[element] =
      ${Writing.sequence[element, tuple]('tuple)}

  final class ToChain[element, tuple <: NonEmptyTuple]
  extends Conversion[tuple, Chain[element] & Exactly[element]]:
    transparent inline def apply(tuple: tuple): Chain[element] & Exactly[element] =
      ${Writing.chain[element, tuple]('tuple)}

  final class ToSet[element, tuple <: NonEmptyTuple] extends Conversion[tuple, Set[element]]:
    transparent inline def apply(tuple: tuple): Set[element] = ${Writing.set[element, tuple]('tuple)}

  final class ToMap[key, value, tuple <: NonEmptyTuple]
  extends Conversion[tuple, Map[key, value] & Exactly[value]]:
    transparent inline def apply(tuple: tuple): Map[key, value] & Exactly[value] =
      ${Writing.map[key, value, tuple]('tuple)}

  final class ToLedger[key, value, tuple <: NonEmptyTuple]
  extends Conversion[tuple, Ledger[key, value] & Exactly[value]]:
    transparent inline def apply(tuple: tuple): Ledger[key, value] & Exactly[value] =
      ${Writing.ledger[key, value, tuple]('tuple)}

  // The empty collections, from `()` and from nothing else of type `Unit`.
  final class NoList extends Conversion[Unit, List[Nothing]]:
    transparent inline def apply(unit: Unit): List[Nothing] = ${Writing.vacant[List[Nothing]]('unit, '{List.empty})}

  final class NoSequence[element] extends Conversion[Unit, Sequence[element]]:
    transparent inline def apply(unit: Unit): Sequence[element] =
      ${Writing.vacant[Sequence[element]]('unit, '{Sequence[element]()})}

  final class NoChain extends Conversion[Unit, Chain[Nothing]]:
    transparent inline def apply(unit: Unit): Chain[Nothing] =
      ${Writing.vacant[Chain[Nothing]]('unit, '{Chain.empty})}

  final class NoSet[element] extends Conversion[Unit, Set[element]]:
    transparent inline def apply(unit: Unit): Set[element] = ${Writing.vacant[Set[element]]('unit, '{Set[element]()})}

  final class NoMap[key, value] extends Conversion[Unit, Map[key, value]]:
    transparent inline def apply(unit: Unit): Map[key, value] =
      ${Writing.vacant[Map[key, value]]('unit, '{Map[key, value]()})}

  final class NoLedger[key, value] extends Conversion[Unit, Ledger[key, value]]:
    transparent inline def apply(unit: Unit): Ledger[key, value] =
      ${Writing.vacant[Ledger[key, value]]('unit, '{Ledger[key, value]()})}
