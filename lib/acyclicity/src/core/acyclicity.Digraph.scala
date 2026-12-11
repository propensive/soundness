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

import anticipation.*
import contingency.*
import denominative.*
import murmuration.*
import prepositional.*
import spectacular.*
import vacuous.*

// A finite directed graph that may contain cycles, as a persistent value: an insertion-ordered
// map from each node to the set of nodes it points at — under the dependency reading, its
// dependencies. Every edge target is a node (the constructors close the node set), so a dangling
// edge is unrepresentable. Only the forward direction is stored, which is why the operations
// that need a node's predecessors — `-`, `bypass`, `ancestors`, `lineage` and the
// `Bidirectional` instance — take a `Dysasymptotic.LinearScan`: finding them is a scan of every
// edge, a cost outside the question's scope, and the gate makes a program say so where it
// accepts that cost. The transpose is computed once per value and kept.
//
// Nothing here presumes acyclicity, so `linearized`, `reduction` and `traversal` are not
// offered; `acyclic` checks the graph once and answers the `Dag` that has them.
//
// A graph tells its nodes apart by their `Discernible`, found where it is made and kept with
// it, so that every set and table it makes of them is kept the same way.
object Digraph:
  // From edges alone: both ends of every edge become nodes, in order of first appearance.
  @targetName("fromEdges")
  def apply[node](edges: (node, node)*)
    ( using shape: Map.Shape[node, Any], discernible: node is Discernible )
  :   Digraph[node] =

    // Each node's targets are gathered in a list and made a set once, so that the whole is
    // linear in the edges: a set which grew an edge at a time would be copied for each.
    val gathered = Register[node, scala.List[node]]()

    edges.foreach: (from, to) =>
      gathered(from) = to :: gathered.fetch(from, scala.Nil)
      if !gathered.defines(to) then gathered(to) = scala.Nil

    val register = Register[node, Set[node]]()
    gathered.each { (node, targets) => register(node) = Set.from(targets.reverse) }
    new Digraph(Ledger.freeze(register))

  // Each node with its successors; a successor given no entry of its own becomes a node. The
  // successors' type is a parameter bounded by `Set[node]` rather than `Set[node]` itself: a
  // tuple built with `->` infers its right-hand type through the opaque alias, and only a free
  // variable then unifies with it.
  @targetName("fromPairs")
  def apply[node, successors <: Set[node]](nodes: (node, successors)*)
    ( using shape: Map.Shape[node, Any], discernible: node is Discernible )
  :   Digraph[node] =

    val register = Register[node, Set[node]]()

    nodes.foreach: (node, targets) =>
      val before = register.probe(node, null)
      register(node) = if before == null || Set.nil(before) then targets else Set.concat(before, targets)

      Set.visit(targets): child =>
        if !register.defines(child) then register(child) = Set.vacant(discernible)

    new Digraph(Ledger.freeze(register))

  // From a node set and each node's successors; a successor outside the set becomes a node.
  @targetName("fromNodes")
  def apply[node](nodes: Set[node])(successors: node => Set[node])
    ( using Map.Shape[node, Any], node is Discernible )
  :   Digraph[node] =

    new Digraph(Search.adjacency(Set.iterator(nodes), node => Set.iterator(successors(node))))

  @targetName("fromAdjacency")
  def apply[node](adjacency: Map[node, Set[node]])(using Map.Shape[node, Any], node is Discernible)
  :   Digraph[node] =

    val successors = (node: node) => Set.iterator(Map.at(adjacency, node))
    Digraph.of(Search.adjacency(Set.iterator(Map.keys(adjacency)), successors))

  private[acyclicity] def of[node](adjacency: Search.Adjacency[node])
    ( using Map.Shape[node, Any], node is Discernible )
  :   Digraph[node] =

    new Digraph(adjacency)

  // Two graphs are the same graph if they have the same nodes and the same edges, in whatever
  // order they were given.
  given discernible: [node: Discernible] => (Digraph[node] is Discernible) =
    Discernible.by[Digraph[node]](_.canonical)

  given nodal: [node] => (Digraph[node] is Nodal by node) = new Nodal:
    type Self = Digraph[node]
    type Operand = node

    def nodes(self: Digraph[node]): Iterator[node]^ =
      Iterator.from(Search.nodes(self.adjacency))

    def has(self: Digraph[node], node: node): Boolean = Ledger.defines(self.adjacency, node)

    def successors(self: Digraph[node], node: node): Iterator[node]^ =
      Iterator.from(Set.iterator(self.successors(node)))

  given bidirectional: [node] => (complexity: Dysasymptotic.LinearScan)
  =>  ( Digraph[node] is Bidirectional by node ) = new Bidirectional:
    type Self = Digraph[node]
    type Operand = node

    def predecessors(self: Digraph[node], node: node): Iterator[node]^ =
      Iterator.from(Set.iterator(self.origins(node)))

  // As a collection, a `Digraph` is its nodes, in the order they were given.
  given traversable: [node] => Digraph[node] is Traversable by node =
    digraph => Iterator.from(Search.nodes(digraph.adjacency))

  given inclusive: [node] => Digraph[node] is Inclusive by node =
    (digraph, node) => Ledger.defines(digraph.adjacency, node)

  // Each node with its successors, in the order the nodes were given: `Digraph(a -> Set(b), b ->
  // Set())`.
  given showable: [node: Showable] => Digraph[node] is Showable =
    digraph => render("Digraph(".tt, digraph.adjacency)

  private[acyclicity] def render[node: Showable](prefix: Text, adjacency: Search.Adjacency[node])
  :   Text =

    Ledger.iterator(adjacency).map: (source, targets) =>
      Set.iterator(targets).map(_.show.s).mkString(source.show.s+" -> Set(", ", ", ")")
    . mkString(prefix.s, ", ", ")").tt

  given countable: [node] => Digraph[node] is Countable:
    def size(self: Digraph[node]): Int = Ledger.size(self.adjacency)
    override def nil(self: Digraph[node]): Boolean = Ledger.nil(self.adjacency)

final class Digraph[node] private[acyclicity]
  ( private[acyclicity] val adjacency: Search.Adjacency[node] )
  ( using private[acyclicity] val shape:       Map.Shape[node, Any],
          private[acyclicity] val discernible: node is Discernible ):

  private[acyclicity] lazy val transpose: Search.Adjacency[node] =
    Search.transpose(Search.nodes(adjacency), Search.successors(adjacency))

  // The same graph with no order to its nodes, which is what two graphs are compared by.
  private[acyclicity] lazy val canonical: Map[node, Set[node]] =
    Map.from(Ledger.iterator(adjacency))

  private[acyclicity] def origins(node: node): Set[node] = Search.targets(transpose, node)

  def nodes: Set[node] = Set.from(Search.nodes(adjacency))
  def successors(node: node): Set[node] = Search.targets(adjacency, node)

  def edges: Set[(node, node)] =
    Set.from:
      Ledger.iterator(adjacency).flatMap { (from, targets) => Set.iterator(targets).map(from -> _) }

  // The nodes with no successors: under the dependency reading, those depending on nothing.
  def sources: Set[node] =
    Set.from:
      Ledger.iterator(adjacency).collect { case (node, targets) if Set.nil(targets) => node }

  // The nodes with no predecessors: those nothing depends on. Whole-graph in scope, so ungated.
  def sinks: Set[node] = Set.from(Search.nodes(adjacency).filter { node => Set.nil(origins(node)) })

  def invert: Digraph[node] = new Digraph(transpose)
  def digraph: Digraph[node] = this

  // Adds a node, if absent, with no edges.
  def including(node: node)(using Dysasymptotic.LinearEdit): Digraph[node] =
    if Ledger.defines(adjacency, node) then this
    else new Digraph(Ledger.define(adjacency, node, Set.vacant(discernible)))

  def add(from: node, to: node)(using Dysasymptotic.LinearEdit): Digraph[node] =
    new Digraph(Ledger.define(including(to).adjacency, from, Set.insert(successors(from), to)))

  @targetName("addEdge")
  infix def + (edge: (node, node))(using Dysasymptotic.LinearEdit): Digraph[node] = add(edge(0), edge(1))

  // Filled in place, and not one edge at a time: each edit of a graph copies it.
  @targetName("addAll")
  infix def ++ (other: Digraph[node]): Digraph[node] =
    val register = Register[node, Set[node]]()
    Ledger.visit(adjacency) { (node, targets) => register(node) = targets }

    Ledger.visit(other.adjacency): (node, targets) =>
      register(node) = Set.concat(register.fetch(node, Set.vacant(discernible)), targets)

      Set.visit(targets): target =>
        if !register.defines(target) then register(target) = Set.vacant(discernible)

    new Digraph(Ledger.freeze(register))

  def remove(from: node, to: node)(using Dysasymptotic.LinearEdit): Digraph[node] =
    if !Ledger.defines(adjacency, from) then this
    else new Digraph(Ledger.define(adjacency, from, Search.without(successors(from), to)))

  // Drops a node and every edge at either end of it.
  @targetName("removeNode")
  infix def - (node: node)(using Dysasymptotic.LinearScan): Digraph[node] =
    Digraph.of(Search.rerouted(adjacency, scala.collection.Iterator.single(node), false))

  // Drops a node, rerouting each of its predecessors to each of its successors, so that every
  // path through it survives.
  def bypass(node: node)(using Dysasymptotic.LinearScan): Digraph[node] =
    Digraph.of(Search.rerouted(adjacency, scala.collection.Iterator.single(node), true))

  // Bypasses several nodes one at a time, so that connectivity through a run of dropped nodes
  // is preserved. (A `Set`, not a predicate: a lambda argument cannot be told from a node.)
  def bypassAll(nodes: Set[node])(using Dysasymptotic.LinearScan): Digraph[node] =
    Digraph.of(Search.rerouted(adjacency, Set.iterator(nodes), true))

  // The subgraph induced by `keep`: those nodes and the edges among them. A bounded choice of
  // nodes rebuilds the whole map, which is the `LinearSize` cost.
  def subgraph(keep: Set[node])(using Dysasymptotic.LinearSize): Digraph[node] = induced(keep)

  // Renames the nodes; two which are given the same name merge, with their edges united, and
  // the result may therefore contain a cycle. The new nodes are told apart by the instance
  // found for them where the call is written, which is why this is a method and no `Mappable`
  // instance: a typeclass's `map` has no place for it.
  def map[node2](lambda: node => node2)(using Map.Shape[node2, Any], node2 is Discernible)
  :   Digraph[node2] =

    renamed(lambda)

  private[acyclicity] def renamed[node2](lambda: node => node2)
    ( using shape2: Map.Shape[node2, Any], discernible2: node2 is Discernible )
  :   Digraph[node2] =

    val register = Register[node2, Set[node2]]()

    Ledger.visit(adjacency): (node, targets) =>
      val renamed = lambda(node)

      register(renamed) =
        Set.concat(register.fetch(renamed, Set.vacant(discernible2)), Set.map(targets, lambda))

    new Digraph(Ledger.freeze(register))

  private def missing(node: node): Text = Universal.toString(node).tt

  def reachable(node: node): Set[node] raises Dag.Error =
    if !Ledger.defines(adjacency, node)
    then abort(Dag.Error(Dag.Error.Reason.NodeMissing(missing(node))))
    else Search.reachable(node, Search.successors(adjacency))

  private def induced(keep: Set[node]): Digraph[node] = Digraph.of(Search.induced(adjacency, keep))

  // The subgraph a node reaches, itself included.
  def descendants(node: node): Digraph[node] raises Dag.Error = induced(reachable(node))

  // The subgraph that reaches a node, itself included.
  def ancestors(node: node)(using Dysasymptotic.LinearScan): Digraph[node] raises Dag.Error =
    if !Ledger.defines(adjacency, node)
    then abort(Dag.Error(Dag.Error.Reason.NodeMissing(missing(node))))
    else induced(Search.reachable(node, Search.successors(transpose)))

  def lineage(node: node)(using Dysasymptotic.LinearScan): Digraph[node] raises Dag.Error =
    induced(Set.concat(reachable(node), Search.reachable(node, Search.successors(transpose))))

  // A cycle, if the graph has one: a list of nodes each pointing at the next, ending where it
  // began.
  def cycle: Optional[List[node]] =
    Search.topological(Search.nodes(adjacency), Search.successors(adjacency)) match
      case Left(witness) => List.from(witness)
      case Right(_)      => Unset

  // The one checked conversion: O(n + e), once, after which the `Dag` needs no checks.
  def acyclic: Dag[node] raises Dag.Error =
    Search.topological(Search.nodes(adjacency), Search.successors(adjacency)) match
      case Left(_)  => abort(Dag.Error(Dag.Error.Reason.Cyclic))
      case Right(_) => Dag.unchecked(adjacency)
