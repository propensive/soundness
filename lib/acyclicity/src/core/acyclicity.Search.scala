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
import scala.collection.mutable as scm
import scala.util.boundary, boundary.break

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

    val found = Ledger.read(adjacency, node)
    if found == null then Set.vacant(discernible) else found

  def successors[node](adjacency: Adjacency[node])(using node is Discernible)
  :   node => sc.Iterator[node] =

    node => Set.iterator(targets(adjacency, node))

  def nodes[node](adjacency: Adjacency[node]): sc.Iterator[node] =
    List.iterator(Ledger.keys(adjacency))

  // A set without one of its elements.
  def without[node](set: Set[node], node: node)(using node is Discernible, Map.Shape[node, Any])
  :   Set[node] =

    if !Set.has(set, node) then set else
      val pool = Pool[node]()
      Set.visit(set) { element => if element != node then pool.add(element) }
      Set.freeze(pool)

  // The elements of a set which another has.
  def within[node](set: Set[node], keep: Set[node])(using node is Discernible, Map.Shape[node, Any])
  :   Set[node] =

    val pool = Pool[node]()
    Set.visit(set) { element => if Set.has(keep, element) then pool.add(element) }
    Set.freeze(pool)

  // The part of an adjacency among the nodes of `keep`.
  def induced[node](adjacency: Adjacency[node], keep: Set[node])
    ( using node is Discernible, Map.Shape[node, Any] )
  :   Adjacency[node] =

    val register = Register[node, Set[node]]()

    Ledger.visit(adjacency): (node, targets) =>
      if Set.has(keep, node) then register(node) = within(targets, keep)

    Ledger.freeze(register)

  // An adjacency with nodes dropped, one after another: each predecessor of a dropped node
  // loses its edge to it, and, if `bypass`, points instead at what the node pointed at.
  //
  // The adjacency is thawed once, which copies its arrays and hashes nothing; each node then
  // costs a scan of the rows for its predecessors, and a rewrite of those rows alone.
  def rerouted[node](adjacency: Adjacency[node], nodes: sc.Iterator[node], bypass: Boolean)
    ( using discernible: node is Discernible, shape: Map.Shape[node, Any] )
  :   Adjacency[node] =

    val register = Ledger.thaw(adjacency)
    val absent = Set.vacant(discernible)
    val origins = scm.ArrayBuffer[node]()

    nodes.foreach: node =>
      if register.defines(node) then
        // A node which points at itself is not carried onward: it is the node being dropped.
        val onward = if bypass then without(register.fetch(node, absent), node) else absent
        origins.clear()

        register.each: (from, targets) =>
          if Set.has(targets, node) && !discernible.equal(from, node) then origins += from

        origins.foreach: from =>
          val kept = without(register.fetch(from, absent), node)
          register(from) = if Set.nil(onward) then kept else Set.concat(kept, onward)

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
  def topological[node](nodes: sc.Iterator[node], successors: node => sc.Iterator[node])
    ( using discernible: node is Discernible, shape: Map.Shape[node, Any] )
  :   Either[sci.List[node], sci.List[node]] =

    val entered = Pool[node]()
    val finished = Pool[node]()
    val order = scm.ListBuffer[node]()
    val path = scm.ArrayBuffer[node]()               // the grey chain
    val pending = scm.ArrayBuffer[sc.Iterator[node]]()  // each grey node's unvisited successors

    boundary:
      nodes.foreach: start =>
        if !entered.has(start) then
          entered.add(start)
          path += start
          pending += successors(start)

          // Terminated by state: the chain empties when every node reached is black.
          while path.nonEmpty do
            val iterator = pending(pending.length - 1)

            if iterator.hasNext then
              val next = iterator.next()

              if !entered.has(next) then
                entered.add(next)
                path += next
                pending += successors(next)
              else if !finished.has(next) then
                val from = path.indexWhere(discernible.equal(_, next))
                break(Left(path.drop(from).toList :+ next))
            else
              val done = path.remove(path.length - 1)
              pending.remove(pending.length - 1)
              finished.add(done)
              order += done

      Right(order.toList)

  // Everything reachable from `start`, inclusive, by an iterative search with a visited set:
  // total on cyclic input, and O(reach) in both time and stack. The visited set is the result:
  // it is filled in place and frozen as it stands.
  def reachable[node](start: node, successors: node => sc.Iterator[node])
    ( using discernible: node is Discernible, shape: Map.Shape[node, Any] )
  :   Set[node] =

    val seen = Pool[node]()
    seen.add(start)
    val stack = scm.ArrayBuffer[node](start)

    // Terminated by state: every node is pushed at most once, when first seen.
    while stack.nonEmpty do
      val next = stack.remove(stack.length - 1)
      successors(next).foreach: child =>
        if !seen.has(child) then
          seen.add(child)
          stack += child

    Set.freeze(seen)

  // Every edge reversed, every node kept, in the nodes' own order.
  def transpose[node](nodes: sc.Iterator[node], successors: node => sc.Iterator[node])
    ( using node is Discernible, Map.Shape[node, Any] )
  :   Adjacency[node] =

    val order = nodes.toList
    val origins = Register[node, sci.List[node]]()
    order.foreach { node => origins(node) = sci.Nil }

    order.foreach: node =>
      successors(node).foreach: child =>
        origins(child) = node :: origins.fetch(child, sci.Nil)

    val register = Register[node, Set[node]]()
    origins.each { (node, sources) => register(node) = Set.from(sources) }
    Ledger.freeze(register)

  // The adjacency of every node, closed over edge targets, in the nodes' own order.
  def adjacency[node](nodes: sc.Iterator[node], successors: node => sc.Iterator[node])
    ( using discernible: node is Discernible, shape: Map.Shape[node, Any] )
  :   Adjacency[node] =

    val register = Register[node, Set[node]]()

    nodes.foreach: node =>
      val targets = Set.from(successors(node))
      register(node) = Set.concat(register.fetch(node, Set.vacant(discernible)), targets)

      Set.visit(targets): target =>
        if !register.defines(target) then register(target) = Set.vacant(discernible)

    Ledger.freeze(register)
