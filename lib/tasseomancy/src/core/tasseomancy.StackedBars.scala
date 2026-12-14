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
package tasseomancy

import Framing.*
import cartouche.*
import denominative.*
import murmuration.Traversable
import prepositional.*
import rudiments.*
import symbolism.*
import vacuous.*
import savagery.Svg.{Figure, Group}
import murmuration.to

object StackedBars:
  case class Fit(bands: Bands, ordinate: Scale)

  // A stacked chart draws the same components as a grouped one.
  trait Style extends Bars.Style

  // The running totals of a category's positive and negative values, stacked apart.
  private case class Stack(positive: Double, negative: Double)

  given traversable: [collection, x, y]
  =>  ( traversable: collection is Traversable by Series[x, y] )
  =>  ( categorical: x is Categorical, continuous: y is Continuous, calibration: y is Calibration )
  =>  collection is Plottable in StackedBars to StackedBars.Fit by StackedBars.Style =
    plottable[collection, y]: collection =>
      traversable.traverse(collection).map(columnOf(_)).to[List]

  // The stack of each band, which begins empty and is raised or lowered by each mark in turn.
  // A band's index is one `Bands.index` gave, so it is within the array made for the bands.
  private def empty(count: Int): Array[Stack]^ =
    val stacks: Array[Stack]^ = Array.allocate[Stack](count)
    stacks.fill(Stack(0.0, 0.0))
    stacks

  private def totals(all: List[Column], bands: Bands): Array[Stack]^{} =
    val stacks: Array[Stack]^ = empty(bands.count)

    all.foreach: column =>
      column.marks.foreach: mark =>
        bands.index(mark.category).let: band =>
          raise(stacks, band, mark.y)

    Array.freeze(stacks)

  // Puts a mark of height `y` upon its band's stack, above it or below it by its sign, and
  // gives the span the mark covers. The stacks are a parameter because an array is read
  // through `at` as one, and not as the local value which made it.
  private def raise(stacks: Array[Stack]^, band: Int, y: Double): (Double, Double) =
    val stack = stacks.at(band.z).or(Stack(0.0, 0.0))
    val from = if y >= 0.0 then stack.positive else stack.negative
    val to = from + y
    stacks(band) = if y >= 0.0 then Stack(to, stack.negative) else Stack(stack.positive, to)
    (from, to)

  private def plottable[data, y: {Continuous as continuous, Calibration as calibration}]
    ( columns: data -> List[Column] )
  :   data is Plottable in StackedBars to StackedBars.Fit by StackedBars.Style =

    new Plottable:
      type Self = data
      type Form = StackedBars
      type Result = StackedBars.Fit
      type Operand = StackedBars.Style

      def fit(form: StackedBars, data: data): StackedBars.Fit =
        val all = columns(data)
        val bands = Bands(categories(all))

        val extent = totals(all, bands).fold(Extent.empty): (acc, stack) =>
          acc.include(stack.positive).include(stack.negative)

        val scale =
          form.ordinate.or(calibration)
          . scale(extent.lowerOr0, extent.upperOr1, true, continuous.notation)

        StackedBars.Fit(bands, scale)

      def accommodates(form: StackedBars, fit: StackedBars.Fit, data: data): Boolean =
        val all = columns(data)

        val known = all.all: column =>
          column.marks.all: mark => fit.bands.index(mark.category).present

        val within = totals(all, fit.bands).all: stack =>
          fit.ordinate.accommodates(stack.positive) && fit.ordinate.accommodates(stack.negative)

        known && within

      def draw(form: StackedBars, data: data, fit: StackedBars.Fit)
        ( using style:    StackedBars.Style,
                palette:  ChartPalette,
                metric:   FontMetric,
                arranger: Arranger )
      :   Chart.Drawing =

        val all = columns(data)
        val names = all.map(_.name)
        val layout = Framing.layout(fit.bands, fit.ordinate, names)
        val frame = layout.frame
        val barWidth = frame.width*fit.bands.width*(1.0 - style.barGap)

        arrange:
          canvas(page)
          val axesParts = axes(frame, fit.bands, fit.ordinate)
          val stacks: Array[Stack]^ = empty(fit.bands.count)
          var index = 0

          val seriesParts = all.map: column =>
            val color = palette.color(index)

            val figures = column.marks.fold(List[Figure]()): (acc, mark) =>
              fit.bands.index(mark.category).lay(acc): band =>
                val (from, to) = raise(stacks, band, mark.y)
                val x0 = frame.x(fit.bands.centre(band)) - barWidth/2.0
                val y0 = frame.y(fit.ordinate.unit(from))
                val y1 = frame.y(fit.ordinate.unit(to))
                avoid(Obstacle.Box(x0, y0.min(y1), barWidth, (y1 - y0).abs))
                val bar = style.bar(point(x0, y0.min(y1)), barWidth, (y1 - y0).abs, color, index)
                bar.reverse + acc

            val part = seriesId(index) -> Group(figures.reverse, id = seriesId(index))
            index += 1
            part

          val legend = legendPart(layout.legend, names)
          Framing.drawing(axesParts + seriesParts + legend)

// Bars stacked by category: each series' value sits on the total of those before it, so that a
// bar's full height is the category's total. Positive and negative values stack apart, in
// opposite directions from zero.
case class StackedBars(ordinate: Optional[Calibration] = Unset)
