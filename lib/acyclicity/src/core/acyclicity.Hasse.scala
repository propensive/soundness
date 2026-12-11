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

import fulminate.*
import murmuration.Iterator
import prepositional.*
import rudiments.at
import vacuous.*

object Hasse:
  // Build the Hasse diagram (covering relation) of the poset on `elements` ordered
  // by `lessOrEqual` (where `lessOrEqual(a, b)` means `a ≤ b`). Elements are
  // inserted one at a time; each insertion locates its immediate supertypes by
  // descending from the current maxima and its immediate subtypes by ascending
  // from the current minima, pruning whole subtrees as soon as a comparison rules
  // them out (transitivity). Comparisons are memoised, so no pair is tested twice.
  //
  // The tables are shared cells, which the local methods that fill them may all hold; each is
  // entered for one read or one write, and never while a comparison is being made.
  def apply[element](elements: Set[element])(lessOrEqual: (element, element) => Boolean)
    ( using discernible: element is Discernible )
  :   Hasse[element] =

    val greater = Registry.Shared[element, Set[element]]()  // node -> immediate supertypes
    val lesser = Registry.Shared[element, Set[element]]()   // node -> immediate subtypes
    val maxima = Pool.Shared[element]()
    val minima = Pool.Shared[element]()
    val aliases = Registry.Shared[element, element]()
    val memo = Registry.Shared[(element, element), Boolean]()
    val none: Set[element] = Set.vacant(discernible)

    def le(left: element, right: element): Boolean =
      discernible.equal(left, right) || memo(_.at((left, right))).or:
        val result = lessOrEqual(left, right)
        memo(_((left, right)) = result)
        result

    def above(node: element): Set[element] =
      greater(_.at(node)).or(panic(m"an element was reached before it was inserted"))

    def below(node: element): Set[element] =
      lesser(_.at(node)).or(panic(m"an element was reached before it was inserted"))

    def insert(x: element): Unit =
      val parents = Pool.Shared[element]()
      val seenDown = Pool.Shared[element]()

      // `node` is already known to be a supertype of `x`; find the immediate ones.
      def descend(node: element): Unit =
        val lower = Set.iterator(below(node)).filter(le(x, _)).toList

        if lower.isEmpty then parents(_.add(node))
        else lower.foreach { child => if seenDown(_.admit(child)) then descend(child) }

      Set.visit(maxima(_.snapshot())): max =>
        if le(x, max) && seenDown(_.admit(max)) then descend(max)

      val covering = parents(_.snapshot())

      Set.iterator(covering).find(le(_, x)) match
        case Some(equivalent) =>
          aliases(_(x) = equivalent)   // `x` is equivalent to an existing node; merge

        case None =>
          val children = Pool.Shared[element]()
          val seenUp = Pool.Shared[element]()

          // `node` is already known to be a subtype of `x`; find the immediate ones.
          def ascend(node: element): Unit =
            val higher = Set.iterator(above(node)).filter(le(_, x)).toList

            if higher.isEmpty then children(_.add(node))
            else higher.foreach { parent => if seenUp(_.admit(parent)) then ascend(parent) }

          Set.visit(minima(_.snapshot())): min =>
            if le(min, x) && seenUp(_.admit(min)) then ascend(min)

          val covered = children(_.snapshot())
          greater(_(x) = covering)
          lesser(_(x) = covered)

          // Splice: any direct cover `p → c` between an immediate parent and an
          // immediate child is now mediated by `x`, so redirect it through `x`.
          Set.visit(covering): parent =>
            val spliced = Set.insert(Set.except(below(parent), covered), x)
            lesser(_(parent) = spliced)
            minima(_.remove(parent))

          Set.visit(covered): child =>
            val spliced = Set.insert(Set.except(above(child), covering), x)
            greater(_(child) = spliced)
            maxima(_.remove(child))

          if Set.nil(covering) then maxima(_.add(x))
          if Set.nil(covered) then minima(_.add(x))

    Set.iterator(elements).foreach(insert)
    new Hasse(greater(_.snapshot()), lesser(_.snapshot()), aliases(_.snapshot()))

  // A `Hasse` is a graph whose successors are the covered elements (`children`) and whose
  // predecessors are the covering ones (`parents`); both directions are stored, so neither is
  // gated, and the covering relation of a partial order has no cycle.
  given nodal: [element] => (Hasse[element] is Nodal by element) = new Nodal:
    type Self = Hasse[element]
    type Operand = element

    def nodes(self: Hasse[element]): Iterator[element]^ =
      Iterator.from(Set.iterator(self.elements))

    def has(self: Hasse[element], node: element): Boolean =
      Map.defines(self.greater, self.canonical(node))

    def successors(self: Hasse[element], node: element): Iterator[element]^ =
      Iterator.from(Set.iterator(self.children(node)))

  given bidirectional: [element] => (Hasse[element] is Bidirectional by element) =
    new Bidirectional:
      type Self = Hasse[element]
      type Operand = element

      def predecessors(self: Hasse[element], node: element): Iterator[element]^ =
        Iterator.from(Set.iterator(self.parents(node)))

  given topological: [element] => Hasse[element] is Topological =
    new Topological { type Self = Hasse[element] }

case class Hasse[element] private[acyclicity]
  ( private[acyclicity] val greater: Map[element, Set[element]],   // immediate supertypes (↑)
    private[acyclicity] val lesser:  Map[element, Set[element]],   // immediate subtypes (↓)
    private[acyclicity] val aliases: Map[element, element] )
  ( using private[acyclicity] val discernible: element is Discernible ):

  private[acyclicity] def canonical(node: element): element = Map.probe(aliases, node, node)

  private def related(relation: Map[element, Set[element]], node: element): Set[element] =
    val found = Map.read(relation, node)
    if found == null then Set.vacant(discernible) else found

  def parents(node: element): Set[element] = related(greater, canonical(node))
  def children(node: element): Set[element] = related(lesser, canonical(node))
  def elements: Set[element] = Map.keys(greater)

  def maxima: Set[element] =
    Set.from(Set.iterator(elements).filter { node => Set.nil(related(greater, node)) })

  def minima: Set[element] =
    Set.from(Set.iterator(elements).filter { node => Set.nil(related(lesser, node)) })

  // The covering relation as a `Dag`, each element pointing at those it covers; acyclic because a
  // partial order is.
  def dag: Dag[element] = Dag.unchecked(Ledger.from(Map.iterator(lesser)))

  // The same relation read upward: each element pointing at those covering it.
  def invert: Hasse[element] = new Hasse(lesser, greater, aliases)

  // The relation with `value` set against every element of `ends`, in one pass.
  private def joined(relation: Map[element, Set[element]], ends: Set[element], value: element)
  :   Map[element, Set[element]] =

    val registry = Registry[element, Set[element]]()
    Map.visit(relation) { (node, related) => registry(node) = related }
    registry(value) = Set.vacant(discernible)

    Set.visit(ends): end =>
      registry(end) = Set.insert(registry.fetch(end, Set.vacant(discernible)), value)

    Map.freeze(registry)

  // Attach `value` below every current minimum in one comparison-free sweep — it
  // is, by construction, less than everything (e.g. `Nothing` among types).
  def bottom(value: element): Hasse[element] =
    val mins = minima
    new Hasse(Map.define(greater, value, mins), joined(lesser, mins, value), aliases)

  // Attach `value` above every current maximum in one comparison-free sweep.
  def top(value: element): Hasse[element] =
    val maxs = maxima
    new Hasse(joined(greater, maxs, value), Map.define(lesser, value, maxs), aliases)
