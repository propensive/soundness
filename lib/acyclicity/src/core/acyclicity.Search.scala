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

import scala.collection as sc
import scala.collection.immutable as sci
import scala.util.boundary, boundary.break

import denominative.*
import murmuration.*
import prepositional.*
import rudiments.{at, each}
import symbolism.*
import vacuous.*

// The algorithms every representation shares, each a function of a node iterator and a
// successor relation alone — so the persistent and the frozen forms differ in what they store,
// never in how they search. Successors are dependencies throughout: a topological order lists a
// node after its successors.
//
// Every table a search fills tells its nodes apart by their `Discernible`, which the graph was
// made with, and is of the kind its `Map.Shape` chooses.
private[acyclicity] object Search:
  // An adjacency: each node with the set of nodes it points at, in the order the nodes were
  // given.
  type Adjacency[node] = Ledger[node, Set[node]]

  // The nodes `node` points at, which are none if it is not a node at all.
  def targets[node](adjacency: Adjacency[node], node: node)(using discernible: node is Discernible)
  :   Set[node] =

    adjacency.at(node).or(Set.vacant(discernible))

  // A successor relation, over whatever a graph keeps a node's successors in: `each` visits
  // them all, and `cursor` gives them a step at a time. The searches below ask for nothing
  // else, so a graph of ours is searched through its own sets, and one of another kind through
  // its own iterators, with nothing copied for either.
  //
  // `cursor` is the one seam to the standard library's iterator: the depth-first search keeps,
  // for each node on its path, the successors it has not yet visited, and resumes among them
  // when it returns to the node, which no walk of a whole collection can do.
  //
  // `set` gives them as a set of ours, for the graph a search builds: a graph which keeps such
  // sets answers with the one it has.
  abstract class Relation[node]:
    def each(node: node)(visit: node => Unit): Unit
    def cursor(node: node): sc.Iterator[node]
    def set(node: node): Set[node]

  def relation[node](successors: node => Set[node]): Relation[node]^{successors} =
    new Relation[node]:
      def each(node: node)(visit: node => Unit): Unit = successors(node).each(visit)
      def cursor(node: node): sc.Iterator[node] = Set.iterator(successors(node))
      def set(node: node): Set[node] = successors(node)

  def relation[self, node](graph: self)
    ( using nodal: self is Nodal by node, discernible: node is Discernible )
  :   Relation[node] =

    new Relation[node]:
      def each(node: node)(visit: node => Unit): Unit = nodal.successors(graph, node).each(visit)
      def cursor(node: node): sc.Iterator[node] = nodal.successors(graph, node).stdlib
      def set(node: node): Set[node] = nodal.successors(graph, node).to[Set]

  def successors[node](adjacency: Adjacency[node])(using node is Discernible): Relation[node] =
    relation(targets(adjacency, _))

  // Each node's successors as the set they are kept in, for `reachable`.
  def sets[node](adjacency: Adjacency[node])(using node is Discernible): node => Set[node] =
    targets(adjacency, _)

  def nodes[node](adjacency: Adjacency[node]): List[node] = adjacency.keys

  // A set without one of its elements.
  def without[node](set: Set[node], node: node)(using node is Discernible, Map.Shape[node, Any])
  :   Set[node] =

    if !set.has(node) then set else
      val pool = Pool[node]()
      set.each: element => if element != node then pool.add(element)
      Set.freeze(pool)

  // The elements of a set which another has.
  def within[node](set: Set[node], keep: Set[node])(using node is Discernible, Map.Shape[node, Any])
  :   Set[node] =

    val pool = Pool[node]()
    set.each: element => if keep.has(element) then pool.add(element)
    Set.freeze(pool)

  // The part of an adjacency among the nodes of `keep`.
  def induced[node](adjacency: Adjacency[node], keep: Set[node])
    ( using node is Discernible, Map.Shape[node, Any] )
  :   Adjacency[node] =

    val register = Register[node, Set[node]]()

    adjacency.each: (node, targets) => if keep.has(node) then register(node) = within(targets, keep)

    Ledger.freeze(register)

  // An adjacency with nodes dropped, one after another: each predecessor of a dropped node
  // loses its edge to it, and, if `bypass`, points instead at what the node pointed at.
  //
  // The adjacency is thawed once, which copies its arrays and hashes nothing; each node then
  // costs a scan of the rows for its predecessors, and a rewrite of those rows alone.
  def rerouted[node](adjacency: Adjacency[node], nodes: Set[node], bypass: Boolean)
    ( using discernible: node is Discernible, shape: Map.Shape[node, Any] )
  :   Adjacency[node] =

    val register = Ledger.thaw(adjacency)
    val absent = Set.vacant(discernible)
    val origins: Sequence[node]^ = Sequence()

    nodes.each: node =>
      if register.defines(node) then
        // A node which points at itself is not carried onward: it is the node being dropped.
        val onward = if bypass then without(register.fetch(node, absent), node) else absent
        origins.clear()

        register.each: (from, targets) =>
          if targets.has(node) && !discernible.equal(from, node) then origins.add(from)

        origins.each: from =>
          val kept = without(register.fetch(from, absent), node)
          register(from) = if onward.nil then kept else kept + onward

        register.remove(node)

    Ledger.freeze(register)

  // Iterative depth-first search with three colours, O(n + e). `Right` is the postorder, a
  // topological order with every node after its successors; `Left` is a cycle witness — the grey
  // chain from the revisited node to the top of the stack, closed by that node again. The
  // iteration order of `nodes` decides between equally valid orders, so an insertion-ordered
  // representation gives a stable one.
  //
  // The colours are two sets, filled in place: a node is white until it is `entered`, grey
  // until it is `finished`, and black after.
  def topological[node](nodes: List[node], successors: Relation[node]^)
    ( using discernible: node is Discernible, shape: Map.Shape[node, Any] )
  :   Either[sci.List[node], sci.List[node]] =

    val entered = Pool[node]()
    val finished = Pool[node]()
    var order: sci.List[node] = sci.Nil              // the postorder, last first
    val path: Sequence[node]^ = Sequence()           // the grey chain
    val pending: Sequence[sc.Iterator[node]]^ = Sequence()  // each grey node's unvisited successors

    boundary:
      nodes.each: start =>
        if !entered.has(start) then
          entered.add(start)
          path.add(start)
          pending.add(successors.cursor(start))

          // Terminated by state: the chain empties when every node reached is black.
          while path.size > 0 do
            val iterator = pending.read(pending.size - 1)

            if iterator.hasNext then
              val next = iterator.next()

              if !entered.has(next) then
                entered.add(next)
                path.add(next)
                pending.add(successors.cursor(next))
              else if !finished.has(next) then
                val from = path.position(discernible.equal(_, next))
                break(Left(sci.List.tabulate(path.size - from)(index => path.read(from + index)) :+ next))
            else
              val done = path.pull()
              pending.pull()
              finished.add(done)
              order = done :: order

      Right(order.reverse)

  // Everything reachable from `start`, inclusive, by an iterative search with a visited set:
  // total on cyclic input, and O(reach) in both time and stack. The visited set is the result:
  // it is filled in place and frozen as it stands.
  // The search over sets of ours, and below it the search over any other relation: two
  // methods, since the whole cost of either is its walk of each node's successors, and the
  // first walks a set where it stands, with the body of the search as the body of the walk.
  def reachable[node](start: node, successors: node => Set[node])
    ( using discernible: node is Discernible, shape: Map.Shape[node, Any] )
  :   Set[node] =

    val seen = Pool[node]()
    seen.add(start)
    val stack: Sequence[node]^ = Sequence()
    stack.add(start)

    // Terminated by state: every node is pushed at most once, when first seen.
    while stack.size > 0 do
      successors(stack.pull()).each: child =>
        if !seen.has(child) then
          seen.add(child)
          stack.add(child)

    Set.freeze(seen)

  def reachable[node](start: node, successors: Relation[node]^)
    ( using discernible: node is Discernible, shape: Map.Shape[node, Any] )
  :   Set[node] =

    val seen = Pool[node]()
    seen.add(start)
    val stack: Sequence[node]^ = Sequence()
    stack.add(start)

    // Terminated by state, as above.
    while stack.size > 0 do
      successors.each(stack.pull()): child =>
        if !seen.has(child) then
          seen.add(child)
          stack.add(child)

    Set.freeze(seen)

  // Every edge reversed, every node kept, in the nodes' own order.
  def transpose[node](nodes: List[node], successors: Relation[node]^)
    ( using node is Discernible, Map.Shape[node, Any] )
  :   Adjacency[node] =

    val origins = Register[node, sci.List[node]]()
    nodes.each: node => origins(node) = sci.Nil

    nodes.each: node =>
      successors.cursor(node).foreach: child =>
        origins(child) = node :: origins.fetch(child, sci.Nil)

    val register = Register[node, Set[node]]()
    origins.each: (node, sources) => register(node) = Set.from(sources)
    Ledger.freeze(register)

  // The adjacency of every node, closed over edge targets, in the nodes' own order.
  def adjacency[node](nodes: List[node], successors: Relation[node]^)
    ( using discernible: node is Discernible, shape: Map.Shape[node, Any] )
  :   Adjacency[node] =

    val register = Register[node, Set[node]]()

    nodes.each: node =>
      val targets = successors.set(node)
      register(node) = register.fetch(node, Set.vacant(discernible)) + targets

      targets.each: target =>
        if !register.defines(target) then register(target) = Set.vacant(discernible)

    Ledger.freeze(register)
