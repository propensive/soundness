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
package ultimatum

import anticipation.*
import denominative.*
import escapade.*
import gossamer.*
import iridescence.*
import prepositional.*
import profanity.*
import rudiments.{each, indexed, keep}
import symbolism.*
import vacuous.*
import ultimatum.Tui.{Gradient, Reading, Standing, Tick}

object Gaugeable:
  object Palette:
    // The no-import default, chosen from what the terminal can actually render: a caller who
    // imports nothing gets colour that works where they are, and a caller who names a palette has
    // asserted they know what their terminal does. Any `import palettes.…` outranks this, because
    // a lexically-scoped given beats a companion one.
    given adaptive: (termcap: Termcap) => Gaugeable.Palette = termcap.color match
      // Qualified: `import iridescence.*` above brings `iridescence.palettes` into scope under the
      // same name. The two blocks merge in the `soundness` umbrella, so a user still writes
      // `import palettes.emberGaugePalette` and gets this one.
      case ColorDepth.NoColor | ColorDepth.Indexed8 => ultimatum.palettes.monochromeGaugePalette
      case ColorDepth.Indexed16 | ColorDepth.Cube4  => ultimatum.palettes.ansiSixteenGaugePalette
      case ColorDepth.Cube6 | ColorDepth.TrueColor  => ultimatum.palettes.slateGaugePalette

  // The colours a gauge draws with, named by the role each plays rather than by hue, so that one
  // design renders under any palette and one palette serves every design.
  // A real trait, not a structural refinement of `iridescence.Palette`: structural member
  // selection goes through `iridescence.Palette.selectDynamic` — runtime reflection, which Scala
  // Native does not support — whereas these are ordinary virtual calls.
  // `chiaroscuro.JuxtapositionPalette` is declared this way for the same reason.
  // Extending `iridescence.Palette` brings `background`, `foreground`, `subdue`, `accent` and the
  // pairwise `mix` with it, which is how most palettes below derive their track from their fill.
  trait Palette extends iridescence.Palette:
    type Form = Srgb

    // The unfilled part of a bar, the hollow pips, the arc a dial's needle sweeps.
    def track: Color in Srgb

    // The filled part.
    def fill: Color in Srgb

    // The boundary cell of a bar and the head of a marker: brighter than `fill`, so that the bar
    // reads as moving even in a still screenshot.
    def leadingEdge: Color in Srgb

    // Labels and captions.
    def caption: Color in Srgb

    // Present but not competing: completed steps, elapsed times, units.
    def muted: Color in Srgb

    def success: Color in Srgb
    def warning: Color in Srgb
    def danger: Color in Srgb

    // The fill interpolated along a bar's length — `position` is 0 at the left edge and 1 at the
    // right. Only a gradient design consults it; the default is the plain two-stop ramp from the
    // fill to the leading edge.
    def lengthwise: Gradient = Gradient(fill, leadingEdge)

    // The fill as a function of the *value* rather than the position: held at `success` across the
    // lower half, then climbing through `warning` to `danger`. What a battery or a load meter uses.
    def severity: Gradient = Gradient(success, success, warning, danger)

    // One background per step, for a ribbon of stages.
    def steps(count: Int): Sequence[Color in Srgb] =
      Sequence.from:
        (0 until count).map: index =>
          lengthwise(if count <= 1 then 0.0 else index.toDouble/(count - 1))

    def colorOf(standing: Standing): Color in Srgb = standing match
      case Standing.Succeeded => success
      case Standing.Failed    => danger
      case Standing.Warned    => warning
      case Standing.Skipped   => muted
      case Standing.Pending   => track
      case Standing.Running   => leadingEdge

  // One generic lifting of any design to the same status made optional, so that optionality is
  // handled here rather than by a parallel design for every family.
  // The `Mandatable` constraint identifies the mandatory type `inner`, so this applies only to
  // genuine optionals and never competes with `inner`'s own instance — which is what keeps
  // `Captioned(Fraction(0.5), …)` unambiguous when both are in scope.
  given optional: [inner <: value, value >: Unset.type: Mandatable to inner]
  =>  ( design: inner is Gaugeable )
  =>  value is Gaugeable =

    new Gaugeable:
      type Self = value

      // The lifted design may have to sweep, which the definite one never does, so it animates
      // whether or not this particular value happens to be present.
      override def period: Optional[Int] = design.period.or(80)
      override def elastic: Boolean = design.elastic

      override def minWidth(status: value): Int =
        status.lay(1): value => design.minWidth(Universal.cast[inner](value))

      override def columns(status: value): Int =
        status.lay(design.absentColumns): value => design.columns(Universal.cast[inner](value))

      override def height(status: value, width: Int): Int =
        status.lay(1): value => design.height(Universal.cast[inner](value), width)

      def rows(status: value, tick: Tick, width: Int): List[Teletype] =
        status.lay(design.absent(tick, width)): value =>
          design.rows(Universal.cast[inner](value), tick, width)

  // How adventurous a design may be with its character repertoire. Every design in the catalogue
  // carries an ASCII rendering as well as its preferred one, so importing `asciiGlyphs` degrades
  // the whole catalogue at once — the single import a caller writing to a dumb terminal, a log
  // capture or a CI transcript needs.
  // `Emoji` is separate from `Unicode` because emoji are the only glyphs that occupy two cells,
  // and a terminal that renders them at one cell will shear every row that uses them.
  object Glyphs:
    // The no-import default: the BMP box-drawing and block glyphs, which every modern terminal
    // has, and no emoji.
    given default: Glyphs = Unicode

  enum Glyphs derives Discernible:
    case Ascii, Unicode, Braille, Emoji

  // Binds a pure design to a live `Reading` and to the form's repaint machinery — the adapter
  // through which a gauge becomes something the layout can host.
  // The design is summoned where the pane is built, so the palette, glyph repertoire and metric it
  // captured are the ones the *user's* imports chose, not the driver's.
  class Fixture[status: Gaugeable as design](reading: Reading[status])
  extends ultimatum.Tui.Fixture:
    // Monotonic, so that a spinner does not jump when the system clock is stepped; and per-gauge,
    // so that two spinners started at different moments stay independently phased.
    private val started: Long = System.nanoTime

    private def tick: Tick =
      Tick.at((System.nanoTime - started)/1000000L, design.period.or(1000))

    override def period: Optional[Int] = design.period

    private[ultimatum] override def bindWake(wake: () => Unit): Unit = reading.bindWake(wake)

    // The width reported is the design's preferred width, which the solver treats as a minimum;
    // an elastic design will be given more if the layout has it, and `rows` is told what it got.
    def measure(width: Int): (Int, Int) =
      val status = reading()
      (design.columns(status), design.height(status, width.max(1)))

    def render(canvas: Board^, focused: Boolean): Unit =
      val status = reading()
      val width = canvas.width

      if width >= design.minWidth(status) then
        // A gauge has a handful of rows, so counting them to clip at the canvas is cheap.
        import proscenium.dysasymptotics.linearSize

        design.rows(status, tick, width).keep(canvas.height).indexed.each: (line, row) =>
          canvas.move(Prim, row)
          canvas.put(line)

      canvas.flush()

  // A design occupying exactly one row, which is nearly all of them.
  abstract class Row[status] extends Gaugeable:
    type Self = status
    def row(status: status, tick: Tick, width: Int): Teletype

    def rows(status: status, tick: Tick, width: Int): List[Teletype] =
      List(row(status, tick, width))

// A design for rendering a value of type `Self` as a terminal gauge: a one-cell spinner, a
// full-width progress bar, a multi-row checklist. The *status type is the key*, so importing a
// different choice package substitutes a different design for the same application code, with no
// other edit.
// Rendering is pure — a status, a clock reading and a width map to styled rows — so a design
// captures nothing, sits safely inside a pane tree (which must stay pure under capture checking),
// and is testable by calling it. Everything effectful lives in the two adapters,
// `Gaugeable.Fixture` and `Inlay`.
trait Gaugeable extends Typeclass:
  // How long, in milliseconds, until the design wants redrawing irrespective of its status;
  // `Unset` for a design that changes only when its status does. A spinner returns its frame
  // interval. `Form` takes the minimum over the live gauges and arms a single timer.
  def period: Optional[Int] = Unset

  // The narrowest width at which this design renders something meaningful. Given less, the driver
  // draws nothing rather than something broken.
  def minWidth(status: Self): Int = 1

  // The width the design would like. A bar is happy with whatever it is given, so this is its
  // preferred size; a spinner is exactly this wide and no wider.
  def columns(status: Self): Int = minWidth(status)

  // The rows the design occupies at `width` cells: one for a spinner or a bar, one per step for a
  // checklist, two for a dial. This is what lets a gauge push the rest of the layout around.
  def height(status: Self, width: Int): Int = 1

  // Whether the design should take all the width it is offered (a bar) or be held at `columns` (a
  // spinner, a status glyph, a counter).
  def elastic: Boolean = true

  // Render at exactly `width` cells. Every row must measure exactly `width` under the ambient
  // metric, and there must be exactly `height(status, width)` of them.
  def rows(status: Self, tick: Tick, width: Int): List[Teletype]

  // How to draw when there is no status at all — the `Unset` of an `Optional`. "Not measured" is a
  // different claim from "no progress", so a bar sweeps here rather than sitting empty, and a
  // spinner draws its frames. The default is blank, which is right for a design with nothing to
  // say without a value.
  def absent(tick: Tick, width: Int): List[Teletype] = List(Teletype(t" "*width.max(0)))

  // The width to claim when there is no status to measure.
  def absentColumns: Int = 1
