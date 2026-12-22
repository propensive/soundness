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
package dendrology

import acyclicity.*
import anticipation.*
import denominative.*
import gossamer.*
import prepositional.*
import rudiments.*
import spectacular.*
import vacuous.*
import murmuration.to

object DagDiagram:
  // Any graph that admits a topological order: a `Dag`, a frozen `Topology`, a `Hasse`.
  def apply[graph, node](dag: graph)
    ( using nodal:       graph is Nodal by node,
            topological: graph is Topological,
            discernible: node is Discernible )
  :   DagDiagram[node] =

    val nodes: Sequence[node] = dag.linearized.to[Sequence]
    val indexes: Map[node, Int] = nodes.indexed.map { (node, index) => node -> index.n0 }.to[Map]

    // A flat exclusive scratch array rather than a nested `Array[Array[Int]]`: writing
    // through an element read of a nested array is rejected by separation checking.
    val n = nodes.size
    val layout: scala.Array[Int]^ = new scala.Array[Int](n*n)

    // Every edge is between two of the graph's nodes, so each end has an index.
    dag.edges.each: (source, destination) =>
      indexes.at(source).let: si =>
        indexes.at(destination).let: di =>
          layout(si*n + di) |= 1

          if di + 1 < si then Interval.zerary(di + 1, si).each: between =>
            layout(between.n0*n + di) |= 2
            layout(si*n + between.n0) |= 4

    DagDiagram:
      List.build[(List[Tile], node)]: lines =>
        nodes.iterate: row =>
          val tiles = List.range(0, row.n0).map: column =>
            DagDiagram.Tile.fromOrdinal(layout(row.n0*n + column))

          lines.add((tiles, nodes(row)))

  given printable: [node: Showable] => (style: Style[Text]) => DagDiagram[node] is Printable =
    (diagram, termcap) => (diagram.render[Text] { node => t"▪ $node" }).join(t"\n")

  enum Tile derives Discernible:
    case Space, CornerNe, Vertical, TeeE, Horizontal, TeeN, Crossing, Junction
    case CornerNw, CornerSe, CornerSw, TeeW, TeeS, Node

  trait Style[line] extends beneficence.Findable:
    def serialize(tiles: List[Tile], node: line): line

  case class TextualStyle[line: Textual as textual]
    ( space:      Text,
      cornerNe:   Text,
      vertical:   Text,
      teeE:       Text,
      horizontal: Text,
      teeN:       Text,
      crossing:   Text,
      junction:   Text )
  extends Style[line]:
    import gossamer.Textual.concatenable
    import symbolism.*
    import Tile.*

    def serialize(tiles: List[Tile], node: line): line =
      textual(tiles.map(text(_)).join)+node

    def text(tile: Tile): Text = tile match
      case Space      => space
      case CornerNe   => cornerNe
      case Vertical   => vertical
      case TeeE       => teeE
      case Horizontal => horizontal
      case TeeN       => teeN
      case Crossing   => crossing
      case Junction   => junction
      case _          => space

    def followOnText(tile: Tile): Text = tile match
      case Space | Horizontal | CornerNe | TeeN | Junction => space
      case _                                               => vertical

case class DagDiagram[node](lines: List[(List[DagDiagram.Tile], node)]):
  val size: Int = lines.fold(0): (count, _) => count + 1

  def render[line](line: node => line)(using style: DagDiagram.Style[line]): List[line] =
    lines.map: (tiles, node) => style.serialize(tiles, line(node))

  def nodes: List[node] = lines.map(_(1))
  def tiles: List[List[DagDiagram.Tile]] = lines.map(_(0))
