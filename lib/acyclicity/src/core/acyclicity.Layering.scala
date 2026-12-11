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

// Deliberate stdlib opt-out: the layering's sequences are stdlib lists and buffers — this
// import shadows the opaque `List` for the whole file, greppably — and both boundaries convert:
// what is read from the `Dag` on the way in, and the `Layering` on the way out, whose fields
// are Soundness collections named in full here. Everything keyed by a node or a vertex is a
// table of Proscenium's, kept by the `Discernible` the graph tells its nodes apart by; those
// the local methods fill are shared cells, which they may all hold.
import scala.collection.immutable.{List, Nil}
import scala.collection.mutable as scm

import fulminate.*
import rudiments.at
import vacuous.*

object Ranking:
  // The companion default, outranked by a `rankings` given imported by name.
  given default: Ranking = Ranking.LongestPath

// How `Dag#layered` assigns each node to a layer. `LongestPath` places every node one layer
// below its deepest dependency, so sources share layer 0; `Balanced` then pulls every node
// with dependents down to the layer above its shallowest dependent, shortening long edges.
enum Ranking:
  case LongestPath, Balanced

object Layering:
  // A slot in a layer: either a node of the graph, or the point at which an edge spanning
  // several layers passes through this one, so every link joins adjacent layers.
  object Vertex:
    // A vertex is told apart by which kind it is and by the node or nodes it names: an
    // instance cannot be derived for an enumeration whose cases have a type parameter.
    given discernible: [node: Discernible] => (Vertex[node] is Discernible) =
      Discernible.by[Vertex[node]](_.kind, _.upper, _.lower)

  enum Vertex[node]:
    case Real(value: node)
    case Virtual(source: node, target: node)

    private[acyclicity] def kind: Int = this match
      case Real(_)       => 0
      case Virtual(_, _) => 1

    private[acyclicity] def upper: node = this match
      case Real(value)        => value
      case Virtual(source, _) => source

    private[acyclicity] def lower: node = this match
      case Real(value)        => value
      case Virtual(_, target) => target

  private type Adjacency[node] = Register.Shared[Vertex[node], List[Vertex[node]]]

  // The value a table holds for a key which the layering has put there.
  private def known[key, value](map: Map[key, value], key: key): value =
    val found = Map.read(map, key)
    if found == null then panic(m"a vertex was read before it was placed") else found

  // How many sweeps the crossing reduction runs before settling for the best ordering it has
  // seen; dot uses the same bound.
  private val iterations: Int = 24

  // Whether the links `a` and `b`, as (upper, lower) positions, cross.
  private def crossed(a: (Int, Int), b: (Int, Int)): Boolean =
    (a(0) < b(0) && a(1) > b(1)) || (a(0) > b(0) && a(1) < b(1))

  // A node's successors as the stdlib list the arithmetic below runs on.
  private def successors[node](dag: Dag[node], node: node): List[node] =
    Set.iterator(dag.successors(node)).to(List)

  private[acyclicity] def crossingsAmong(links: List[(Int, Int)]): Int =
    links.zipWithIndex.map { (a, i) => links.drop(i + 1).count(crossed(a, _)) }.sum

  // A `Dag` is acyclic by construction, so there is nothing here that can fail.
  private[acyclicity] def apply[node](dag: Dag[node], ranking: Ranking): Layering[node] =
    given discernible: (node is Discernible) = dag.discernible
    val order: List[node] = proscenium.List.iterator(dag.linearized).to(List)

    if order.isEmpty then Layering(proscenium.Sequence.empty, proscenium.Sequence.empty) else
      val topo: Map[node, Int] = Map.from(order.zipWithIndex)
      val dependents: Dag[node] = dag.invert
      val ranks = Registry.Shared[node, Int]()

      def rank(node: node): Int =
        ranks(_.at(node)).or(panic(m"a node was ranked before one it points at"))

      order.foreach: n =>
        val level = successors(dag, n).map(rank).maxOption.fold(0)(_ + 1)
        ranks(_(n) = level)

      if ranking == Ranking.Balanced then order.reverse.foreach: n =>
        val below = successors(dependents, n)

        if below.nonEmpty then
          val level = below.map(rank).min - 1
          ranks(_(n) = level)

      val depth: Int = order.map(rank).max + 1

      // Adjacency of the working graph: `down(i)` maps each vertex of layer `i` to its
      // neighbours in layer `i + 1`, `up(i + 1)` the reverse, both in a deterministic order.
      val down: scala.Array[Adjacency[node]] =
        scala.Array.fill(depth)(Register.Shared[Vertex[node], List[Vertex[node]]]())

      val up: scala.Array[Adjacency[node]] =
        scala.Array.fill(depth)(Register.Shared[Vertex[node], List[Vertex[node]]]())

      def neighbours(adjacency: Adjacency[node], vertex: Vertex[node]): List[Vertex[node]] =
        adjacency(_.fetch(vertex, Nil))

      def link(layer: Int, upper: Vertex[node], lower: Vertex[node]): Unit =
        down(layer) { register => register(upper) = lower :: register.fetch(upper, Nil) }
        up(layer + 1) { register => register(lower) = upper :: register.fetch(lower, Nil) }

      // Every vertex, in the order the layers are first populated.
      val members: scala.Array[Register.Shared[Vertex[node], Unit]] =
        scala.Array.fill(depth)(Register.Shared[Vertex[node], Unit]())

      def member(layer: Int): List[Vertex[node]] =
        proscenium.List.iterator(members(layer)(_.keys)).to(List)

      order.foreach: child =>
        members(rank(child))(_(Vertex.Real(child)) = ())

        successors(dag, child).sortBy(known(topo, _)).foreach: parent =>
          val between: List[(Int, Vertex[node])] =
            (rank(parent) + 1 until rank(child)).to(List).map(_ -> Vertex.Virtual(parent, child))

          val ends = (rank(parent) -> Vertex.Real(parent), rank(child) -> Vertex.Real(child))
          val chain: List[(Int, Vertex[node])] = ends(0) :: between ::: List(ends(1))

          chain.foreach: (layer, vertex) => members(layer)(_(vertex) = ())

          chain.zip(chain.tail).foreach:
            case ((layer, upper), (_, lower)) => link(layer, upper, lower)

      // The neighbour lists were built by prepending; restore first-seen order.
      def restore(adjacency: Adjacency[node]): Unit =
        proscenium.List.iterator(adjacency(_.keys)).foreach: vertex =>
          adjacency { register => register(vertex) = register.fetch(vertex, Nil).reverse }

      down.foreach(restore)
      up.foreach(restore)

      // The current ordering of each layer, and each vertex's position within it.
      val layers: scala.Array[scm.ArrayBuffer[Vertex[node]]] =
        scala.Array.fill(depth)(scm.ArrayBuffer())

      val positions: scala.Array[Registry.Shared[Vertex[node], Int]] =
        scala.Array.fill(depth)(Registry.Shared[Vertex[node], Int]())

      def position(layer: Int)(vertex: Vertex[node]): Int =
        positions(layer)(_.at(vertex)).or(panic(m"a vertex was read before it was placed"))

      def reindex(layer: Int): Unit =
        positions(layer)(_.clear())

        layers(layer).zipWithIndex.foreach: (v, i) => positions(layer)(_(v) = i)

      // Initial order: layer 0 in topological order, each later layer by first reach from
      // the layer above, with anything unreached (a source sunk by `Balanced`) appended.
      layers(0) ++= member(0)
      reindex(0)

      (1 until depth).foreach: layer =>
        val reached = Register.Shared[Vertex[node], Unit]()

        layers(layer - 1).foreach: v =>
          neighbours(down(layer - 1), v).foreach { below => reached(_(below) = ()) }

        member(layer).foreach { vertex => reached(_(vertex) = ()) }
        layers(layer) ++= proscenium.List.iterator(reached(_.keys))
        reindex(layer)

      // The weighted median of a vertex's neighbours' positions in the fixed adjacent layer,
      // or -1 for a vertex with no neighbours there, which keeps its place.
      def median(neighbours: List[Vertex[node]], fixed: Int): Double =
        val sorted = neighbours.map(position(fixed)).sorted.to(scala.IndexedSeq)
        val count = sorted.length
        val middle = count/2

        if count == 0 then -1.0
        else if count%2 == 1 then sorted(middle).toDouble
        else if count == 2 then (sorted(0) + sorted(1))/2.0
        else
          val left = (sorted(middle - 1) - sorted(0)).toDouble
          val right = (sorted(count - 1) - sorted(middle)).toDouble
          (sorted(middle - 1)*right + sorted(middle)*left)/(left + right)

      // Reorders a layer by its vertices' medians in the fixed adjacent layer, leaving the
      // vertices with no neighbours there where they are.
      def reorder(layer: Int, adjacency: Adjacency[node], fixed: Int): Unit =
        val medians: Map[Vertex[node], Double] =
          Map.from(layers(layer).map { v => v -> median(neighbours(adjacency, v), fixed) })

        val anchored: Set[Int] =
          Set.from(layers(layer).zipWithIndex.collect { case (v, i) if known(medians, v) < 0 => i })

        val movable: scm.Queue[Vertex[node]] =
          scm.Queue.from(layers(layer).filter(known(medians, _) >= 0).sortBy(known(medians, _)))

        val next = layers(layer).zipWithIndex.map: (v, i) =>
          if Set.has(anchored, i) then v else movable.dequeue()

        layers(layer).clear()
        layers(layer) ++= next
        reindex(layer)

      // Crossings between the links of `left` and `right`, in that order, with both adjacent
      // layers fixed; comparing this against the reverse order decides a transposition.
      def crossingsOf(layer: Int, left: Vertex[node], right: Vertex[node]): Int =
        def count(adjacency: Adjacency[node], fixed: Int): Int =
          val lefts = neighbours(adjacency, left).map(position(fixed))
          val rights = neighbours(adjacency, right).map(position(fixed))
          lefts.map { a => rights.count(_ < a) }.sum

        val above = if layer > 0 then count(up(layer), layer - 1) else 0
        val below = if layer < depth - 1 then count(down(layer), layer + 1) else 0
        above + below

      // Swaps adjacent vertices while a swap removes crossings, settling by recursion.
      def transpose(layer: Int): Unit =
        val improved = (0 until layers(layer).length - 1).foldLeft(false): (state, i) =>
          val left = layers(layer)(i)
          val right = layers(layer)(i + 1)

          if crossingsOf(layer, left, right) > crossingsOf(layer, right, left) then
            layers(layer)(i) = right
            layers(layer)(i + 1) = left
            reindex(layer)
            true
          else
            state

        if improved then transpose(layer)

      def linksBelow(layer: Int): List[(Int, Int)] =
        layers(layer).to(List).flatMap: u =>
          neighbours(down(layer), u).map: l => position(layer)(u) -> position(layer + 1)(l)

      def crossings: Int = (0 until depth - 1).map { i => crossingsAmong(linksBelow(i)) }.sum

      var best: Int = crossings
      var bestLayers: List[List[Vertex[node]]] = layers.iterator.map(_.to(List)).to(List)

      // Alternating sweeps: downward fixes the layer above, upward the layer below; the
      // search stops when the drawing is planar or two sweeps in a row find nothing.
      def sweep(iteration: Int, stale: Int): Unit =
        if best > 0 && iteration < iterations && stale < 2 then
          if iteration%2 == 0 then
            (1 until depth).foreach: layer => reorder(layer, up(layer), layer - 1)
          else
            (depth - 2 to 0 by -1).foreach: layer => reorder(layer, down(layer), layer + 1)

          (0 until depth).foreach(transpose)

          val current = crossings

          if current < best then
            best = current
            bestLayers = layers.iterator.map(_.to(List)).to(List)
            sweep(iteration + 1, 0)
          else
            sweep(iteration + 1, stale + 1)

      sweep(0, 0)

      val finalPosition: List[Map[Vertex[node], Int]] =
        bestLayers.map { layer => Map.from(layer.zipWithIndex) }

      val links: List[List[(Int, Int)]] =
        bestLayers.zipWithIndex.init.map: (layer, i) =>
          layer.flatMap: u =>
            neighbours(down(i), u).map: l =>
              known(finalPosition(i), u) -> known(finalPosition(i + 1), l)

      Layering
        ( proscenium.Sequence.from(bestLayers.map(proscenium.Sequence.from(_))),
          proscenium.Sequence.from(links.map(proscenium.List.from(_))) )

// The result of `Dag#layered`: the nodes arranged in layers, dependencies above dependents,
// each layer ordered to reduce the crossings between the links joining it to its neighbours.
// `links(i)` joins layer `i` to layer `i + 1` as pairs of positions within each. The layers,
// and the positions within one, are read by index, so both are `Sequence`s; a layer's links
// are only traversed.
case class Layering[node]
  ( layers: proscenium.Sequence[proscenium.Sequence[Layering.Vertex[node]]],
    links:  proscenium.Sequence[proscenium.List[(Int, Int)]] )
  ( using node is Discernible ):

  import Layering.Vertex

  // Every real node with the index of its layer and its position within it, in drawn order.
  private def placed: scala.Iterator[(node, Int, Int)] =
    proscenium.Sequence.iterator(layers).zipWithIndex.flatMap: (layer, rank) =>
      proscenium.Sequence.iterator(layer).zipWithIndex.collect:
        case (Vertex.Real(node), position) => (node, rank, position)

  lazy val rank: Map[node, Int] =
    Map.from(placed.map { (node, rank, _) => node -> rank })

  lazy val position: Map[node, Int] =
    Map.from(placed.map { (node, _, position) => node -> position })

  lazy val crossings: Int =
    proscenium.Sequence.iterator(links).map: links =>
      Layering.crossingsAmong(proscenium.List.iterator(links).to(List))

    . sum
