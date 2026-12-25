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
import parasite.*
import profanity.*
import quantitative.*
import rudiments.*
import spectacular.*
import symbolism.*
import vacuous.*

import ultimatum.Tui.{Arrangement, BorderStyle, EditorField, Extent, FlowExtent, Form, MenuField,
    Occupancy, Pane, Panes, Region, ScrollFixture, Sizing}

// Construct a leaf panel: a fractional weight and optional per-axis bounds,
// plus deferred `content` that runs (with its `Extent` in context) once the
// layout has been solved and the panel's rectangle is known.
def panel
  ( fraction:  Double        = 1.0,
    minWidth:  Int           = 0,
    maxWidth:  Optional[Int] = Unset,
    minHeight: Int           = 0,
    maxHeight: Optional[Int] = Unset )
  ( content: (Extent^) ?-> Unit )
:   Pane =

  val sizing = Sizing(fraction, minWidth, maxWidth, minHeight, maxHeight)
  Pane.Leaf(sizing, extent => content(using extent))

// A leaf panel hosting an interactive, focusable line editor.
def editor
  ( initial:   LineEditor    = LineEditor(),
    fraction:  Double        = 1.0,
    minWidth:  Int           = 0,
    maxWidth:  Optional[Int] = Unset,
    minHeight: Int           = 0,
    maxHeight: Optional[Int] = Unset )
:   Pane =

  Pane.Widget(Sizing(fraction, minWidth, maxWidth, minHeight, maxHeight), EditorField(initial))

// A leaf panel hosting an interactive, focusable selection menu.
def menu[item: {Showable, Discernible}]
  ( options:   List[item],
    current:   item,
    fraction:  Double        = 1.0,
    minWidth:  Int           = 0,
    maxWidth:  Optional[Int] = Unset,
    minHeight: Int           = 0,
    maxHeight: Optional[Int] = Unset )
:   Pane =

  val sizing = Sizing(fraction, minWidth, maxWidth, minHeight, maxHeight)
  Pane.Widget(sizing, MenuField(SelectMenu(options, current)))

// A split whose children sit side by side as columns (distributing width): a
// strip of panes across the terminal, on the `File` axis.
// A scrolling viewport pane. Takes the FIXTURE rather than its content: the caller keeps
// the handle to drive `scroll`/`toBottom` (a form focuses it for Up/Down instead).
def scrolling(fixture: ScrollFixture): Pane = Pane.Widget(Sizing(), fixture)

def strip(panes: Pane*): Pane = Pane.Branch(Sizing(), Arrangement.Strip, Panes(panes*))

// A column split over a live container, whose children can change while running.
def strip(panes: Panes): Pane = Pane.Branch(Sizing(), Arrangement.Strip, panes)

// A split whose children stack as rows (distributing height), on the `Rank` axis.
// Arrange panes row-major in a grid of `columns` columns whose widths are negotiated across
// every row, so cells in a column align; `gap` leaves blank cells between columns and rows.
def grid(columns: Int, gap: Int = 0)(panes: Pane*): Pane =
  Pane.Branch(Sizing(), Arrangement.Grid(columns, gap), Panes(panes*))

def stack(panes: Pane*): Pane = Pane.Branch(Sizing(), Arrangement.Stack, Panes(panes*))

// A row split over a live container, whose children can change while running.
def stack(panes: Panes): Pane = Pane.Branch(Sizing(), Arrangement.Stack, panes)

// Wrap `child` in a box-drawing border. Each requested side becomes a thin leaf
// panel whose content is regenerated from its solved size, so an edge always
// spans the bordered region exactly and re-rules itself when the layout resizes.
// A corner is drawn only where two requested sides meet, so a partial border
// (e.g. only `top`) is a single rule with no corners. The border reserves one
// extra row or column on each requested side, propagated by the solver (each
// edge's fixed bound flows up as the cross-axis limit of its band).
def border
  ( style:  BorderStyle = BorderStyle.light,
    top:    Boolean     = true,
    right:  Boolean     = true,
    bottom: Boolean     = true,
    left:   Boolean     = true )
  ( child: Pane )
:   Pane =

  // A horizontal rule filling its width: a single fixed-height row.
  def horizontalRule: Pane = panel(minHeight = 1, maxHeight = 1):
    val extent = summon[Extent]
    extent.move(Prim, Prim)
    extent.put(style.horizontal*extent.width)

  // A vertical rule filling its height: a single fixed-width column.
  def verticalRule: Pane = panel(minWidth = 1, maxWidth = 1):
    val extent = summon[Extent]
    var row = 0

    while row < extent.height do
      extent.move(Prim, row.z)
      extent.put(style.vertical)
      row += 1

  // A single cell holding one corner glyph.
  def corner(glyph: Text): Pane =
    panel(minWidth = 1, maxWidth = 1, minHeight = 1, maxHeight = 1)(summon[Extent].put(glyph))

  // The middle band: the child flanked by whichever vertical edges are requested.
  val middle =
    val edge: List[Pane] = if left then List(verticalRule) else Nil
    strip(((edge + List(child)) + (if right then List(verticalRule) else Nil: List[Pane]))*)

  // A horizontal band (the top or bottom): a rule flanked by whichever corners
  // are requested (a corner appears only where a vertical edge also meets it).
  def band(leftCorner: Text, rightCorner: Text): Pane =
    val start: List[Pane] = if left then List(corner(leftCorner)) else Nil
    val end: List[Pane] = if right then List(corner(rightCorner)) else Nil
    strip(((start + List(horizontalRule)) + end)*)

  val head: List[Pane] = if top then List(band(style.topLeft, style.topRight)) else Nil
  val foot: List[Pane] = if bottom then List(band(style.bottomLeft, style.bottomRight)) else Nil
  stack(((head + List(middle)) + foot)*)

// Drive an interactive layout, looping over terminal events until the user exits.
// Used inside `interactive`. In `Fullscreen` mode the layout takes over the
// terminal via the alternate screen buffer (restored on exit) and fills its
// height; in `Inline` mode it renders a variable-height block at the cursor
// without the alternate buffer, leaving scrollback intact.
// Named `conduct` — it conducts the interaction — rather than `form`, which collided at the
// `soundness` umbrella with telekinesis's HTML-form renderer, arbitrarily shadowing this
// entry point for umbrella users (issue #1876); `Form`, the live pane-tree model it drives,
// keeps its name.
def conduct(mode: Occupancy = Occupancy.Fullscreen)(pane: Pane)
  ( using terminal: Terminal^,
          monitor:   Monitor,
          probate:   Probate,
          anchoring: Tui.Block.Anchoring,
          growth:    Tui.Block.Growth,
          shrink:    Tui.Block.Shrink )
:   Unit =

  // A container mutation wakes the loop by putting a redraw event on the spool.
  val wake = () => terminal.events.put(Terminal.Info.Redraw)

  // A deferred repaint, woken after `delay` milliseconds (plus a small margin so it lands past the
  // window it was waiting for). Both modes need one: inline mode uses it for the debounced resize
  // repaint, and both use it as the animation tick for gauges.
  val scheduleWake = (delay: Long) =>
    async:
      snooze((delay + 16).toDouble*Milli(Second))
      terminal.events.put(Terminal.Info.Redraw)

    ()

  // The alternate-screen sequences go to the terminal's `Stdio`, which is not the terminal: the
  // block has the terminal to itself.
  given stdio: turbulence.Stdio = terminal.stdio

  mode match
    case Occupancy.Fullscreen =>
      profanity.terminalFeatures.alternateScreenFeature:
        // A buffered root: panels composite into its in-memory grid and each present
        // diffs against what is already on screen, so unchanged cells are never
        // re-emitted (no flicker). `cursor(false)` is recorded now and applied by the
        // first present; `finish` re-shows the cursor on the way out.
        // The root reads the terminal's size from its `metrics` and holds nothing of the
        // terminal, whose events the form is then free to drain.
        val root = Tui.Screen(terminal)
        root.cursor(false)

        // No throttle or debounce: a fullscreen resize repaints immediately (the alternate screen
        // has no scrollback to protect), but the wake is still supplied, for the animation tick.
        try
          Form(root, mode, pane, wake, 0, 0, scheduleWake).run(terminal.eventIterator())
        finally root.finish()

    case Occupancy.Inline =>
      // Resize repaints are throttled to ~10/second and debounced by 50 ms of quiet,
      // so a drag must pause before the block is redrawn; typing stays immediate.
      val root = Tui.Block(terminal)
      Form(root, mode, pane, wake, 100, 50, scheduleWake).run(terminal.eventIterator())

// The leaf indices that must be repainted: any whose rectangle moved or resized
// since the last layout, plus any whose content changed this frame. A leaf whose
// rectangle and content are both unchanged is omitted, so it is left untouched on
// screen — the basis of flicker-free redraw.
def dirtyCells
  ( previous: Sequence[Region],
    current:  Sequence[Region],
    changed:  Set[Int] )
:   Set[Int] =

  // A hot per-frame path: iterate `current` with confined ordinals (`iterate` proves each
  // index against `current`; `pick` re-proves it against `previous`, whose length may
  // legitimately differ), so both reads are bare and nothing is bounds-checked twice. An
  // index beyond `previous` is moved by definition.
  val moved = scala.collection.immutable.Set.newBuilder[Int]

  current.iterate: index =>
    val dirty = previous.pick(index) { ordinal => previous(ordinal) != current(index) }.or(true)
    if dirty then moved += index.n0

  moved.result().to(Set) + changed

// Solve `pane` against `root` once and paint each leaf's content into its
// rectangle (no event loop). An `Tui.Block` is sized to the height its content
// needs and presented at the cursor; any other canvas fills its own height.
def paint(root: Board^, pane: Pane): Unit =
  val height = root match
    case _: Tui.Block  => pane.frame.measure(Arrangement.Stack).min
    case _             => root.height

  root match
    case inline: Tui.Block  => inline.reframe(root.width, height)
    case screen: Tui.Screen => screen.reframe()
    case _                  => ()

  val placement = pane.frame.arrange(Region(0, 0, root.width, height))

  // An explicit iterator loop rather than `.each`: the per-cell closure constructs a `FlowExtent`
  // over the `root` canvas (a capability), and capture checking rejects that fresh capability
  // leaking out through the `.each` lambda's inferred parameter type.
  val cells = pane.leaves.zip(placement.cells).iterator
  var running = true

  while running do cells.next() match
    case Iterator.Exhausted => running = false

    case (leaf: Pane, region: Region) =>
      val extent = FlowExtent(root, region)

      leaf match
        case Pane.Leaf(_, content)   => content(extent)
        case Pane.Widget(_, widget)  => widget.render(extent, false)
        case _                       => ()

      extent.flush()

  root.flush()

// Present `pane` as a static, variable-height block inline at the cursor, leaving
// the cursor on a fresh line below it.
def layout(pane: Pane)
  ( using terminal:  Terminal,
          anchoring: Tui.Block.Anchoring,
          growth:    Tui.Block.Growth,
          shrink:    Tui.Block.Shrink )
:   Unit =

  val root = Tui.Block(terminal)
  paint(root, pane)
  root.finish()

package inlineAnchoring:
  given bottomDockedAnchoring: Tui.Block.Anchoring = Tui.Block.Anchoring.BottomDocked
  given topAnchoring: Tui.Block.Anchoring = Tui.Block.Anchoring.TopAnchored
  given topAfterResizeAnchoring: Tui.Block.Anchoring = Tui.Block.Anchoring.TopAfterResize
  given fullscreenAnchoring: Tui.Block.Anchoring = Tui.Block.Anchoring.Fullscreen
  given flowAnchoring: Tui.Block.Anchoring = Tui.Block.Anchoring.Flow

package inlineGrowth:
  given scrollbackGrowth: Tui.Block.Growth = Tui.Block.Growth.ScrollIntoScrollback
  given clampedGrowth: Tui.Block.Growth = Tui.Block.Growth.ClampToScreen

package inlineShrink:
  given redockBottomShrink: Tui.Block.Shrink = Tui.Block.Shrink.RedockBottom
  given keepTopShrink: Tui.Block.Shrink = Tui.Block.Shrink.KeepTop
