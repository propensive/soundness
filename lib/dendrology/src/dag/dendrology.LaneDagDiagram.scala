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
import symbolism.*
import vacuous.*

import DagDiagram.Tile.*
import murmuration.sortingAlgorithms.timsort
import murmuration.to

object LaneDagDiagram extends LaneDagStyles:
  private case class Lane[node](source: node, target: node, col: Int)

  // A node on its row: the lanes which reach the row, by column; the column the node takes;
  // the columns of the lanes which start at it; and whether an edge runs from it straight to
  // the node on the next row.
  private case class Placed[node]
    ( node:    node,
      column:  Int,
      lanes:   Map[Int, Lane[node]],
      started: Set[Int],
      direct:  Boolean )

  // A cell's edges and crossings as bit flags in an `Int`, so a row is a plain array built in
  // place: there is no mutable cell object for the checker to track. `VerticalPassThrough` and
  // `HorizontalPassThrough` distinguish a pure crossing (a horizontal lane passing over a
  // continuing vertical lane without sharing a node) from a junction where lanes meet.
  private object Cell:
    inline val Top                   = 1
    inline val Down                  = 2
    inline val Left                  = 4
    inline val Right                 = 8
    inline val VerticalPassThrough   = 16
    inline val HorizontalPassThrough = 32

    def tile(cell: Int): DagDiagram.Tile =
      inline def has(inline flag: Int): Boolean = (cell & flag) != 0

      if has(VerticalPassThrough) && has(HorizontalPassThrough) then Crossing
      else (has(Top), has(Down), has(Left), has(Right)) match
        case (false, false, false, false) => Space
        case (true, true, false, false)   => Vertical
        case (false, false, true, true)   => Horizontal
        case (true, false, false, true)   => CornerNe
        case (true, false, true, false)   => CornerNw
        case (false, true, false, true)   => CornerSe
        case (false, true, true, false)   => CornerSw
        case (true, true, false, true)    => TeeE
        case (true, true, true, false)    => TeeW
        case (true, false, true, true)    => TeeN
        case (false, true, true, true)    => TeeS
        case (true, true, true, true)     => Junction
        case _                            => Space

  // Any graph that admits a topological order: a `Dag`, a frozen `Topology`, a `Hasse`.
  def apply[graph, node](dag: graph)
    ( using nodal:       graph is Nodal by node,
            topological: graph is Topological,
            discernible: node is Discernible )
  :   LaneDagDiagram[node] =

    val nodes: Sequence[node] = dag.linearized.to[Sequence]

    if nodes.nil then LaneDagDiagram(Nil) else
      val rowOf: Map[node, Int] = nodes.indexed.map { (node, index) => node -> index.n0 }.to[Map]

      // The edges to each node's dependants, by the node: `Dag` does not expose its adjacency.
      val forward: Map[node, Set[(node, node)]] = dag.edges.group(_(1))

      var lanes: Map[Int, Lane[node]] = Map()
      var width: Int = 1

      val placed: Sequence[Placed[node]] = Sequence.build[Placed[node]]: placed =>
        nodes.iterate: row =>
          val current = nodes(row)
          val reaching = lanes
          val continuing = reaching.filter: (_, lane) => lane.target != current

          // The node takes the middle one of the lanes which end at it, or else the first
          // column which no lane is passing through.
          val terminating: Sequence[Int] =
            reaching.to[List].filter { (_, lane) => lane.target == current }.map(_(0)).sort
            . to[Sequence]

          // The columns in use below this row: at first those of the lanes passing through.
          val taken: Registry[Int, Lane[node]]^ = Map.thaw(continuing)

          val column: Int =
            terminating.at((terminating.size/2).z).or(nearestFree(0, taken, 0, false))

          // An edge to the node on the next row is drawn straight to it; every other one
          // takes a lane, in the order of the rows they lead to.
          val next: Optional[node] = nodes.at(row.next)

          val targets: List[node] = forward.at(current).lay(List[node]()): edges =>
            edges.to[List].map(_(0)).order(rowOf.at(_).or(-1))

          val direct: Boolean = next.lay(false): next => targets.has(next)
          val indirects: List[node] = next.lay(targets): next => targets.filter(_ != next)

          val started: List[Lane[node]] = List.build[Lane[node]]: started =>
            indirects.each: target =>
              val lane = Lane(current, target, nearestFree(column, taken, 0, true))
              taken(lane.col) = lane
              started.add(lane)

          lanes = Map.freeze(taken)
          width = started.fold(width.max(column + 1)): (width, lane) => width.max(lane.col + 1)
          placed.add(Placed(current, column, reaching, started.map(_.col).to[Set], direct))

      LaneDagDiagram:
        List.build[(List[DagDiagram.Tile], Optional[node])]: rows =>
          var above: Optional[Placed[node]] = Unset

          placed.each: row =>
            above.let: above => rows.add((connectorRow(above, row, width), Unset))
            rows.add((nodeRow(row, width), row.node))
            above = row

  // The free column nearest to `center`, the lower of two which are equally near; or, when not
  // `around`, the first one free at or after it.
  @tailrec
  private def nearestFree[node]
    ( center: Int, taken: Registry[Int, Lane[node]]^, distance: Int, around: Boolean )
  :   Int =

    if around && center - distance >= 0 && taken.at(center - distance).absent
    then center - distance
    else if taken.at(center + distance).absent then center + distance
    else nearestFree(center, taken, distance + 1, around)

  // The row between the node `above` and the node of `row`, which carries every lane from
  // the one to the other.
  private def connectorRow[node: Discernible](above: Placed[node], row: Placed[node], width: Int)
  :   List[DagDiagram.Tile] =

    val cells = new scala.Array[Int](width)

    def drawBend(topEntry: Int, bottomExit: Int, continuing: Boolean): Unit =
      if topEntry == bottomExit then
        cells(topEntry) |= Cell.Top
        cells(topEntry) |= Cell.Down
        if continuing then cells(topEntry) |= Cell.VerticalPassThrough
      else
        val left = topEntry.min(bottomExit)
        val right = topEntry.max(bottomExit)
        cells(topEntry) |= Cell.Top
        cells(topEntry) |= (if topEntry < bottomExit then Cell.Right else Cell.Left)

        Interval.zerary(left + 1, right).each: between =>
          cells(between.n0) |= Cell.Left
          cells(between.n0) |= Cell.Right
          cells(between.n0) |= Cell.HorizontalPassThrough

        cells(bottomExit) |= (if topEntry < bottomExit then Cell.Left else Cell.Right)
        cells(bottomExit) |= Cell.Down

    // Each bend only adds to the cells it crosses, so the order the lanes are drawn in does
    // not matter.
    row.lanes.each: (col, lane) =>
      if lane.target == row.node then drawBend(col, row.column, false)
      else if above.started.has(col) then drawBend(above.column, col, false)
      else drawBend(col, col, true)

    if above.direct then drawBend(above.column, row.column, false)

    List.from(cells.iterator.map(Cell.tile))

  private def nodeRow[node: Discernible](row: Placed[node], width: Int): List[DagDiagram.Tile] =
    List.range(0, width).map: column =>
      if column == row.column then Node
      else if row.lanes.at(column).lay(false)(_.target != row.node) then Vertical
      else Space

  given printable: [node: Showable] => (style: LaneDagDiagram.Style[Text])
  =>  LaneDagDiagram[node] is Printable =
    (diagram, termcap) => diagram.render[Text]{ node => t" $node" }.join(t"\n")

  private def keepRow[node](row: (List[DagDiagram.Tile], Optional[node])): Boolean =
    val (tiles, node) = row

    if node.present then true else
      val onlyPassThrough = tiles.all: tile => tile == Vertical || tile == Space
      val verticalCount = tiles.count(_ == Vertical)
      !(onlyPassThrough && verticalCount != 1)

  // The number of columns in the widest row.
  private def columns[node](rows: List[(List[DagDiagram.Tile], Optional[node])]): Int =
    rows.fold(0): (count, row) => count.max(row(0).fold(0) { (count, _) => count + 1 })

  private def defaultWidths[node](rows: List[(List[DagDiagram.Tile], Optional[node])]): List[Int] =
    List.fill(columns(rows))(2)

  private def computeWidths[node, line]
    ( rows:  List[(List[DagDiagram.Tile], Optional[node])],
      glyph: node => line,
      style: LaneDagDiagram.Style[line] )
  :   List[Int] =

    val widths = scala.Array.fill(columns(rows))(2)

    rows.each: (tiles, node) =>
      node.let: node =>
        tiles.where(_ == Node).let: index =>
          val width = style.width(glyph(node))
          if width > widths(index.n0) then widths(index.n0) = width

    List.from(widths.iterator)

case class LaneDagDiagram[node](lines: List[(List[DagDiagram.Tile], Optional[node])]):
  val size: Int = lines.fold(0): (count, _) => count + 1

  def render[line](label: node => line)(using style: LaneDagDiagram.Style[line]): List[line] =
    val widths = LaneDagDiagram.defaultWidths(lines)

    lines.map: (tiles, node) => style.serialize(tiles, Map[Int, line](), widths, node.let(label))

  def render[line](glyph: node => line, label: node => line)
    ( using style: LaneDagDiagram.Style[line] )
  :   List[line] =

    val widths = LaneDagDiagram.computeWidths(lines, glyph, style)

    lines.map: (tiles, node) =>
      val glyphs: Map[Int, line] = node.lay(Map[Int, line]()): node =>
        tiles.where(_ == Node).lay(Map[Int, line]()): index => Map(index.n0 -> glyph(node))

      style.serialize(tiles, glyphs, widths, node.let(label))

  def compact: LaneDagDiagram[node] = LaneDagDiagram(lines.filter(LaneDagDiagram.keepRow))

  def nodes: List[node] = lines.map(_(1)).compact
  def tiles: List[List[DagDiagram.Tile]] = lines.map(_(0))
