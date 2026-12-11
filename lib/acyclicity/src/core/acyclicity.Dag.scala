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

import scala.collection.immutable as sci

import anticipation.*
import contingency.*
import denominative.*
import fulminate.*
import murmuration.*
import nomenclature.*
import prepositional.*
import rudiments.at
import spectacular.*
import vacuous.*

// A directed acyclic graph as a persistent value: the representation of `Digraph`, with the
// fact that it holds no cycle established once, at construction — the factories check, and
// every edit either cannot create a cycle (`-`, `remove`, `bypass`, `subgraph`, `descendants`)
// or checks the one path that could (`add`) or answers a `Digraph` (`+`, `++`, `map`). What
// acyclicity buys is `linearized`, `reduction` and `traversal` without a failure mode, and the
// `Topological` instance that lets the generic operations have them too.
//
// Whole-graph queries that depend on reachability — `closure`, `reduction` — go through the
// frozen form, whose bit matrix answers them in O(e·n/64); a graph queried that way more than
// once should be frozen once and kept. As in `Digraph`, the operations needing a node's
// predecessors take a `Dysasymptotic.LinearScan`.
object Dag:
  @targetName("fromEdges")
  def apply[node](edges: (node, node)*)(using Map.Shape[node, Any], node is Discernible)
  :   Dag[node] raises Dag.Error =

    Digraph(edges*).acyclic

  // An explicit `Tactic` rather than `raises`: under separation checking a context-function
  // result would hide the (possibly capturing) `successors` parameter.
  // Each node with its successors; a successor given no entry of its own becomes a node.
  @targetName("fromPairs")
  def apply[node, successors <: Set[node]](nodes: (node, successors)*)
    ( using Map.Shape[node, Any], node is Discernible )
  :   Dag[node] raises Dag.Error =

    Digraph(nodes*).acyclic

  @targetName("fromNodes")
  def apply[node](nodes: Set[node])(successors: node => Set[node])
    ( using Tactic[Dag.Error], Map.Shape[node, Any], node is Discernible )
  :   Dag[node] =

    Digraph(nodes)(successors).acyclic

  @targetName("fromAdjacency")
  def apply[node](adjacency: Map[node, Set[node]])(using Map.Shape[node, Any], node is Discernible)
  :   Dag[node] raises Dag.Error =

    Digraph(adjacency).acyclic

  // Acyclic by the topology's invariant, so no check; the caller gives up its handle.
  def apply[node](consume topology: Topology[node]^): Dag[node] = topology.snapshot

  private[acyclicity] def unchecked[node](adjacency: Search.Adjacency[node])
    ( using Map.Shape[node, Any], node is Discernible )
  :   Dag[node] =

    new Dag(adjacency)

  extension (dag: Dag[Text])
    // A node's text names its DOT node, so a text which is not a DOT identifier (empty, or
    // containing a double-quote or a newline) cannot be rendered.
    def dot: Dot raises Name.Error =
      val edges = Set.iterator(dag.edges).map: (a, b) => Name[Dot.Id](a) --> Name[Dot.Id](b)
      Dot.Digraph(None, false, edges.toSeq*)

  // DagError → Dag.Error
  object Error:
    enum Reason(val number: Int) extends Clarification:
      case NodeMissing(node: Text) extends Reason(1)
      case Cyclic                  extends Reason(2)

    given communicable: Reason is Communicable =
      case Reason.NodeMissing(node) => m"the node $node is not present in the graph"
      case Reason.Cyclic            => m"the graph contains a cycle"

  case class Error(reason: Dag.Error.Reason)(using Diagnostics)
  extends fulminate.Error(72, 1, reason.number)(m"the DAG operation failed because $reason")

  // Two graphs are the same graph if they have the same nodes and the same edges, in whatever
  // order they were given.
  given discernible: [node: Discernible] => (Dag[node] is Discernible) =
    Discernible.by[Dag[node]](_.canonical)

  given nodal: [node] => (Dag[node] is Nodal by node) = new Nodal:
    type Self = Dag[node]
    type Operand = node
    def nodes(self: Dag[node]): Iterator[node]^ = Iterator.from(Search.nodes(self.adjacency))
    def has(self: Dag[node], node: node): Boolean = Ledger.defines(self.adjacency, node)

    def successors(self: Dag[node], node: node): Iterator[node]^ =
      Iterator.from(Set.iterator(self.successors(node)))

  given bidirectional: [node] => (complexity: Dysasymptotic.LinearScan)
  =>  ( Dag[node] is Bidirectional by node ) = new Bidirectional:
    type Self = Dag[node]
    type Operand = node

    def predecessors(self: Dag[node], node: node): Iterator[node]^ =
      Iterator.from(Set.iterator(self.origins(node)))

  given topological: [node] => Dag[node] is Topological = new Topological { type Self = Dag[node] }

  // As a collection, a `Dag` is its nodes, in topological order.
  given traversable: [node] => Dag[node] is Traversable by node =
    dag => Iterator.from(List.iterator(dag.linearized))

  given inclusive: [node] => Dag[node] is Inclusive by node =
    (dag, node) => Ledger.defines(dag.adjacency, node)

  given showable: [node: Showable] => Dag[node] is Showable =
    dag => Digraph.render("Dag(".tt, dag.adjacency)

  given countable: [node] => Dag[node] is Countable:
    def size(self: Dag[node]): Int = Ledger.size(self.adjacency)
    override def nil(self: Dag[node]): Boolean = Ledger.nil(self.adjacency)

//
// A graph carries the `Discernible` its nodes are told apart by and the `Map.Shape` of them,
// both found where it was made: every set and table it makes of its nodes is kept by the one
// and is of the kind the other chooses, so that a graph of `Int`s is searched without a node
// being hashed as an object. A graph made of other nodes, by `map` or `flatMap`, has those
// found for them where the call is written.
final class Dag[node] private[acyclicity]
  ( private[acyclicity] val adjacency: Search.Adjacency[node] )
  ( using private[acyclicity] val shape:       Map.Shape[node, Any],
          private[acyclicity] val discernible: node is Discernible ):

  private[acyclicity] lazy val transpose: Search.Adjacency[node] =
    Search.transpose(Search.nodes(adjacency), Search.successors(adjacency))

  // The same graph with no order to its nodes, which is what two graphs are compared by.
  private[acyclicity] lazy val canonical: Map[node, Set[node]] =
    Map.from(Ledger.iterator(adjacency))

  private[acyclicity] def origins(node: node): Set[node] = Search.targets(transpose, node)
  private def missing(node: node): Text = Universal.toString(node).tt

  // The order every whole-graph operation shares, computed once per value: dependencies first.
  private lazy val order: sci.List[node] =
    Search.topological(Search.nodes(adjacency), Search.successors(adjacency)) match
      case Right(order) => order
      case Left(_)      => sci.Nil   // unreachable: the constructors admit no cycle

  def nodes: Set[node] = Set.from(Search.nodes(adjacency))
  def successors(node: node): Set[node] = Search.targets(adjacency, node)

  def edges: Set[(node, node)] =
    Set.from:
      Ledger.iterator(adjacency).flatMap { (from, targets) => Set.iterator(targets).map(from -> _) }

  def sources: Set[node] =
    Set.from:
      Ledger.iterator(adjacency).collect { case (node, targets) if Set.nil(targets) => node }

  def sinks: Set[node] = Set.from(Search.nodes(adjacency).filter { node => Set.nil(origins(node)) })

  // Every node after everything it points at.
  def linearized: List[node] = List.from(order)

  def invert: Dag[node] = new Dag(transpose)
  def digraph: Digraph[node] = Digraph.of(adjacency)

  // The frozen form, for querying; `thaw` is the editable one.
  def freeze: Topology[node]^{} = Topology.of(linearized, Search.successors(adjacency))
  def thaw: Topology[node]^ = Topology(this)

  def including(node: node)(using Dysasymptotic.LinearEdit): Dag[node] =
    if Ledger.defines(adjacency, node) then this
    else new Dag(Ledger.define(adjacency, node, Set.vacant(discernible)))

  // Adds an edge, unless `to` already reaches `from`, which is the one way an edge can close a
  // cycle: O(reach of `to`), and a copy of the graph.
  def add(from: node, to: node)(using Dysasymptotic.LinearEdit): Dag[node] raises Dag.Error =
    if from == to || Set.has(Search.reachable(to, Search.successors(adjacency)), from)
    then abort(Dag.Error(Dag.Error.Reason.Cyclic))
    else new Dag(Ledger.define(including(to).adjacency, from, Set.insert(successors(from), to)))

  // Renames the nodes, answering a `Digraph`, since two nodes may merge into a cycle, with the
  // merged nodes' edges united. The new nodes are told apart by the instance found for them
  // where the call is written.
  def map[node2](lambda: node => node2)(using Map.Shape[node2, Any], node2 is Discernible)
  :   Digraph[node2] =

    digraph.renamed(lambda)

  @targetName("addEdge")
  infix def + (edge: (node, node))(using Dysasymptotic.LinearEdit): Digraph[node] = digraph + edge

  @targetName("addAll")
  infix def ++ (other: Dag[node]): Digraph[node] = digraph ++ other.digraph

  def remove(from: node, to: node)(using Dysasymptotic.LinearEdit): Dag[node] =
    if !Ledger.defines(adjacency, from) then this
    else new Dag(Ledger.define(adjacency, from, Search.without(successors(from), to)))

  @targetName("removeNode")
  infix def - (node: node)(using Dysasymptotic.LinearScan): Dag[node] =
    Dag.unchecked(Search.rerouted(adjacency, scala.collection.Iterator.single(node), false))

  // Rerouting predecessors to successors cannot create a cycle: every predecessor already
  // reaches every successor through the node being dropped.
  def bypass(node: node)(using Dysasymptotic.LinearScan): Dag[node] =
    Dag.unchecked(Search.rerouted(adjacency, scala.collection.Iterator.single(node), true))

  // Bypasses several nodes one at a time, so that connectivity through a run of dropped nodes
  // is preserved. (A `Set`, not a predicate: a lambda argument cannot be told from a node.)
  def bypassAll(nodes: Set[node])(using Dysasymptotic.LinearScan): Dag[node] =
    Dag.unchecked(Search.rerouted(adjacency, Set.iterator(nodes), true))

  private def induced(keep: Set[node]): Dag[node] = Dag.unchecked(Search.induced(adjacency, keep))

  def subgraph(keep: Set[node])(using Dysasymptotic.LinearSize): Dag[node] = induced(keep)

  // Substitutes a graph for each node: the nodes of `lambda(a)` point at every node of
  // `lambda(b)` for each edge `a -> b`, and at their own successors within `lambda(a)`.
  def flatMap[node2](lambda: node => Dag[node2])
    ( using shape2: Map.Shape[node2, Any], discernible2: node2 is Discernible )
  :   Digraph[node2] =

    val register = Register[node2, Set[node2]]()

    Ledger.visit(adjacency): (node, targets) =>
      val replacement = lambda(node)

      val external =
        Set.from(Set.iterator(targets).flatMap { target => Set.iterator(lambda(target).nodes) })

      Ledger.visit(replacement.adjacency): (inner, innerTargets) =>
        val before = register.fetch(inner, Set.vacant(discernible2))
        register(inner) = Set.concat(Set.concat(before, innerTargets), external)

      Set.visit(external): outer =>
        if !register.defines(outer) then register(outer) = Set.vacant(discernible2)

    Digraph.of(Ledger.freeze(register))

  def reachable(node: node): Set[node] raises Dag.Error =
    if !Ledger.defines(adjacency, node)
    then abort(Dag.Error(Dag.Error.Reason.NodeMissing(missing(node))))
    else Search.reachable(node, Search.successors(adjacency))

  def descendants(node: node): Dag[node] raises Dag.Error = induced(reachable(node))

  def ancestors(node: node)(using Dysasymptotic.LinearScan): Dag[node] raises Dag.Error =
    if !Ledger.defines(adjacency, node)
    then abort(Dag.Error(Dag.Error.Reason.NodeMissing(missing(node))))
    else induced(Search.reachable(node, Search.successors(transpose)))

  def lineage(node: node)(using Dysasymptotic.LinearScan): Dag[node] raises Dag.Error =
    induced(Set.concat(reachable(node), Search.reachable(node, Search.successors(transpose))))

  // Both through the frozen form's bit matrix: O(e·n/64), against the O(Σ|reach|) of set unions.
  def closure: Dag[node] = freeze.closure
  def reduction: Dag[node] = freeze.reduction

  // Arranged for drawing: ranked layers, each ordered to minimise the crossings between it and
  // the next (Sugiyama's layered approach, as `dot` draws it).
  def layered(using ranking: Ranking): Layering[node] = Layering(this, ranking)

  // A value for every node from the values of its successors, which are computed first. The
  // values a node is given are a set, so they are told apart by their own instance.
  def traversal[result: Discernible](lambda: (Set[result], node) => result): Map[node, result] =
    val values = Registry[node, result]()

    order.foreach: node =>
      val below = Set.iterator(successors(node)).map: target =>
        values.at(target).or(panic(m"a node was reached before one it points at"))

      values(node) = lambda(Set.from(below), node)

    Map.freeze(values)
