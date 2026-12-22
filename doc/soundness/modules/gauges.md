## Gauges

### About

A long-running program has something to say while it works: how far through it is, that it
is still alive, how fast bytes are moving, and which step of a pipeline is running. These
are shown as *gauges*: spinners, progress bars, meters, sparklines, counters and step
indicators. A gauge is either embedded in a [terminal layout](terminal.md#layout), or drawn
on its own at the cursor.

A gauge is chosen by the *type* of the thing which it displays. What it looks like, what
colors it uses, and which characters it may draw with are three separate decisions. Each is
made by one import, and none of them disturbs the other two.

### On progress display

A display of progress is usually written twice: once as the drawing, and again as the
arithmetic which decides what fits. The two are kept consistent by hand. The result is a bar
which is correct at eighty columns and corrupt at thirty, with a row which overruns, a label
which pushes the bar off the edge, or a percentage which disagrees with the bar beside it.

Separating the two removes the duplication. A design says how to draw a status at whatever
width it is given, and how narrow it can usefully go. The layout says how much room there
is. Neither needs to know what the other decided. A bar which is handed six cells is drawn
in six. Handed three, it becomes a percentage, and handed one, it becomes a single shade. A
design which is chosen by import, independently of the status it draws, is
[decoupling](../../philosophy/decoupling.md) between meaning and appearance.

Everything comes from the `soundness` package, and several choices are in scope:

```scala
import soundness.*
import textMetrics.uniformMetric
import palettes.solarizedDarkGaugePalette
import probates.awaitProbate
import stdios.javaLangSystemStdio
import termcapDefinitions.xtermTrueColorTermcap
import threads.virtualThreads
import Tui.{Captioned, Countdown, Fraction, Meter, Reading, Reckoning, Standing, Step, Transfer}
```

```tabular
column  Import
column  Decides
row  `textMetrics.uniformMetric`  how the width of text is measured, since a gauge is laid out by the width of what it draws
row  `palettes.solarizedDarkGaugePalette`  the colors; with none, a palette is chosen from what the terminal reports
row  `stdios`, `termcapDefinitions`  where the samples print, and what the terminal can display
row  `threads`, `probates`  the [concurrency](concurrency.md) context in which an animated gauge redraws itself
```

### Statuses

What a gauge displays is a value of a specific type, and that type is what selects the
design. The status types are nested in `Tui`, and imported from it above:

```tabular
column  Status
column  Displays
column  Default design
row  `Fraction`  a proportion in `[0, 1]`, clamped  smooth block bar
row  `Reckoning`  `done` against a total that may be unknown  `17/120`
row  `Standing`  how one unit of work turned out  `✓ ✗ ‑`
row  `Duration`  time spent  `2m41s`
row  `Countdown`  time left, clamped at zero  `2m41s`
row  `Captioned`  any status, with a label  derived
row  `Transfer`  bytes moved, with rate and estimate  *none*
row  `Meter`  a reading on a bounded scale  *none*
row  `Sequence[Double]`  samples over time  *none*
row  `Sequence[Step]`  an ordered run of steps  *none*
```

Most of these are types which a program already has. A new type is introduced only where it
has to be *distinct*, because it is the key by which the design is looked up. A proportion
cannot be a plain `Double` without claiming every `Double` in the program for progress bars.
Elapsed time is a [`Duration`](time.md#durations-and-timespans), samples are a
`Sequence[Double]`, and a run of steps is a `Sequence[Step]`. `Countdown` has a type of its
own only so that it can sit beside an elapsed time, with a different design.

Any status may be [`Optional`](optional-values.md), and every design is lifted to that
automatically. `Optional[Fraction]` is progress which may not be known yet, so a job which
starts out unmeasurable, and later learns its total, does not change type half way through.
A design says how to draw when there is no value. A bar sweeps, because an empty bar claims
"no progress" where the truth is "not measured", and a spinner draws its frames. Nothing has
to be written twice for the optional case.

The four statuses with no default are deliberate. A default exists only where every candidate
design is the same height, and says the same thing. A battery, a thermometer and a dial are
not interchangeable. Block and braille sparklines differ in vertical resolution, and so in
what the data shows. A checklist is one row for each step, where a breadcrumb is one row
altogether. And whether a transfer counts in `MB` or `MiB` is an editorial decision. Choosing
silently in those cases would be choosing how much of the caller's layout to occupy, or what
their numbers mean.

### Choosing a design

With no design imported, the defaults apply. `gaugeLine` draws one frame, at a width which
the caller chooses:

```scala fuel
run
##
Out.println(gaugeLine(Fraction(0.42), 40))
Out.println(gaugeLine(Reckoning(17, 120), 7))
Out.println(e"${gaugeLine(Standing.Succeeded, 1)} built")
```

A gauge always needs a width. There is no drawing of a bar which does not know how wide it
is, so a status cannot be printed on its own.

Importing a design by name replaces the default, and nothing else changes:

```scala fuel
run
##
locally:
  import bars.arrowheadBar
  Out.println(gaugeLine(Fraction(0.42), 40))
```

A spinner is what to import when the figure is not worth showing, or is not known. It is
keyed on `Fraction`, as a bar is, and ignores the value. A spinner and a bar are therefore
two designs for the same status, and only one of them can be imported at a time. A layout
which wants both takes one from a [given] in a local scope:

```scala
val resolving =
  given spinner: (Fraction is Gaugeable) = spinners.brailleDotsSpinner
  gauge(Reading(Fraction.indeterminate))
```

The designs are grouped into eight families, each of which is a package to import from:

```tabular
column  Family
column  For
column  Designs
column  Range
row  `spinners`  `Fraction`  42  single-cell braille and block animations to bouncing bars and emoji moon phases
row  `bars`  `Fraction`  18  the smooth eighth-block default through segmented pips and gradient fills to `[###---]`
row  `meters`  `Meter`  6  battery, thermometer, needle, bullet, column and ASCII
row  `sparklines`  `Sequence[Double]`  4  block, tall, dot and ASCII
row  `counters`  `Reckoning`, `Transfer`  9  plain, padded, worded, scaled and percentage counts; transfer reports
row  `standings`  `Standing`  5  ASCII, tick, heavy, square and word markers
row  `processions`  `Sequence[Step]`  5  checklist, breadcrumb, beads, numbered and ribbon
row  `timers`  `Duration`, `Countdown`  5  compact and digital elapsed times; compact, digital and urgent countdowns
```

### Colors and glyphs

Color is an independent choice. A `Gaugeable.Palette` names its colors by *role*, so one design
is drawn under any palette:

```tabular
column  Role
column  Colors
row  `fill`  the filled part of a bar
row  `track`  the unfilled part of a bar, hollow pips, the arc a dial's needle sweeps
row  `leadingEdge`  the boundary cell of a bar and the head of a marker
row  `caption`  labels and captions
row  `muted`  completed steps, elapsed times, units
row  `success`  a succeeded step; the low end of a severity scale
row  `warning`  a warned step; the middle of a severity scale
row  `danger`  a failed step; the top of a severity scale
```

A palette is chosen by import, as `palettes.solarizedDarkGaugePalette` was above. Ten
palettes are provided. They include `monochromeGaugePalette`, which has no hues, and
`ansiSixteenGaugePalette`, whose colors are the canonical values which a sixteen-color
terminal actually has. With no import, an adaptive palette picks by what the terminal
reports. [Colors](colors.md#themes-and-palettes) describes palettes generally.

The repertoire of characters is a third choice, and it degrades every design at once:

```scala fuel
run
##
locally:
  import gaugeGlyphs.asciiGlyphs

  Out.println(gaugeLine(Fraction(0.42), 40))
  Out.println(e"${gaugeLine(Standing.Succeeded, 1)} built")
```

Every design has an ASCII form, and every design which prefers exotic glyphs declares what
to fall back to. Emoji designs become their plainer siblings where the terminal cannot show
them, and under `asciiGlyphs` everything emits seven-bit output. No design carries its
meaning in color alone, so a gauge which is written to a file, or read by someone who cannot
tell red from green, still says what it means.

### Degradation

Every design is drawn at exactly the width which it is given, at every width, and says less
as it narrows, instead of overrunning. A bar drops its end caps below eight cells, becomes a
percentage at four, and becomes a single shade at one:

```scala fuel
run
##
List(40, 20, 8, 4, 1).each: width =>
  Out.println(gaugeLine(Fraction(0.42), width))
```

A row which is composed of several parts sheds them in a declared order. A transfer which
reads

```
14.2 MiB/512 MiB · 3.1 MiB/s · 2m41s left
```

at eighty cells keeps only the figures at thirty. A caption is shortened before it squeezes
the gauge which it labels, and is allowed at most half the row before it begins to cost the
gauge cells.

A sparkline's scale is a choice of design, not part of the data.
`Sparkline.Blocks.scaled(0, 100)` fixes it, so that a steady signal does not look erratic as
the bounds move under it. A sparkline which is narrower than its series is *decimated*: each
cell shows the maximum of the samples which it covers. It is not truncated. A truncated
sparkline would show only the oldest samples, while looking like the whole series, which is
worse than showing less.

### In a layout

`gauge` builds a pane. It takes a `Reading`, which is a mutable cell that holds the current
status. Assigning to the cell publishes the value, and repaints, so a gauge which is driven
from a background task updates itself. An application's [`Cli`](cli.md) provides the console:

```scala fuel
typecheck
##
import dysasymptotics.linearSize
import environments.javaBaseEnvironment
import strategies.throwUnsafely

given console: Console = Console(summon[Stdio])

val progress = Reading(Fraction(0.0))
val work = List(1, 2, 3, 4, 5)

supervise:
  async:
    work.each: item =>
      snooze(0.5*Second)
      progress() = Fraction.of(item, work.size)

  interactive: terminal ?=>
    conduct(Tui.Occupancy.Inline)(stack(gauge(progress)))
```

A gauge reports the intrinsic size of its design each time the layout is solved, so it takes
part in the layout, and does not assume a width. An elastic design fills what it is given.
An inelastic one, such as a spinner or a status glyph, is held to its own width. A design of
several rows, such as a checklist, grows the layout to the number of its steps. A gauge
accepts no input, so Tab skips over it.

A design which animates declares how often it wants to be redrawn. The layout takes the
shortest period among the gauges on screen, and runs one timer for all of them, and none at
all when nothing is animating.

### Standalone

Outside a layout, `whilst` shows a gauge at the cursor for the duration of a block, and
erases it afterwards. Its animation runs as a background task, so it is called under
`supervise`:

```scala fuel
typecheck
##
supervise:
  whilst(Reading(Fraction.indeterminate)):
    snooze(2.0*Second)
```

`gaugeLine` draws a single frame, for a caller which does its own drawing. It is the form to
use when the redrawing is already handled:

```scala
def frame(done: Int, total: Int)(using Stdio): Unit =
  Out.print(e"\r${gaugeLine(Fraction.of(done, total), 40)} $done/$total${csi.el()}")
```

### Composing

`Captioned` labels any status. It derives its design from whichever design the underlying
status already uses, so it is not a choice of style, and needs no import:

```scala fuel
run
##
Out.println(gaugeLine(Captioned(Fraction(0.42), t"resolving dependencies"), 60))
```

A `Sequence[Step]` has five designs, which differ in height:

```tabular
column  Import
column  Draws
column  Height
row  `processions.checklistProcession`  a checklist  one row per step
row  `processions.breadcrumbProcession`  a breadcrumb  one row
row  `processions.beadProcession`  a chain of beads  one row
row  `processions.numberedProcession`  a numbered position  one row
row  `processions.ribbonProcession`  a powerline ribbon  one row
```

A checklist, for example, is drawn in three rows for three steps:

```scala fuel
typecheck
##
import processions.checklistProcession

val steps: Sequence[Step] =
  Sequence
    ( Step(t"resolve", Standing.Succeeded),
      Step(t"compile", Standing.Running),
      Step(t"publish", Standing.Pending) )

val checklist = gauge(Reading(steps))
```

```
✓ resolve
⠋ compile
· publish
```

The running step animates, and each step's marker comes from the same `Standing` vocabulary
which a status glyph of one cell uses.

### Related

- [Terminal](terminal.md#layout) arranges gauges with other panes, and handles input.
- [Colors](colors.md) describes the colors which a palette names.
- [Concurrency](concurrency.md) runs the work which a gauge reports on.
- [Charts](charts.md) draws data which is already complete, where a gauge draws work in
  progress.
