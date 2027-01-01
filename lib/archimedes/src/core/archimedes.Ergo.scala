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
package archimedes

// Deliberate stdlib opt-out, as in `Cell`.
import scala.collection.immutable.Seq
import scala.collection.immutable.{Map, Set}

import anticipation.*
import contingency.*
import fulminate.*
import gossamer.*
import hieroglyph.*
import rudiments.*
import spectacular.*
import symbolism.*
import vacuous.*

import Mathml.*
import denominative.*
import proscenium.dysasymptotics.linearSize

// A parser for "ergo": a one-line shorthand for Presentation MathML that emits
// `archimedes` nodes. The whole expression is delimited by a bracket pair; the
// first character chooses which pair (`(`/`[`/`{`/`⟨`) acts as grouping syntax,
// and every other bracket is a literal `Mo`. Grouped runs are `Mrow` units.
//
// Operators, tightest-binding first:
//   √ prefix              → Msqrt        (an index atom immediately before √ → Mroot)
//   ↗ ↘ (corner scripts)  → Msup/Msub    (one of each on a base merges → Msubsup)
//   ↑ ↓ (centred limits)  → Mover/Munder (one of each merges → Munderover)
//   /                     → Mfrac
//   juxtaposition         → Mrow
//
// Introducers ⋱/⋯/⋮ start a matrix / row-vector / column-vector from the run of
// bracket groups that immediately follows. A space separates adjacent atoms
// (`x y` = two `<mi>`, `xy` = one), and any operator glyph with a missing
// operand degrades to a literal `Mo` (so `(↗)` writes a literal ↗).

object Ergo:
  private val pairs: Map[Char, Char] =
    Map('(' -> ')', '[' -> ']', '{' -> '}', '⟨' -> '⟩')

  private final val Sup    = '↗' // ↗
  private final val Sub    = '↘' // ↘
  private final val Over   = '↑' // ↑
  private final val Under  = '↓' // ↓
  private final val Radical = '√' // √
  private final val Matrix = '⋱' // ⋱
  private final val RowVec = '⋯' // ⋯
  private final val ColVec = '⋮' // ⋮
  private final val Hole   = '\uE000' // interpolator substitution placeholder

  // A postfix attribute directive (see `doc/ergo-directives.md`). `Fixed` sets a
  // constant value with a bare glyph (one glyph per enumerated/boolean value);
  // `Param` reads an open value (length/colour/integer) in the active bracket.
  private enum Directive(val attribute: Text):
    case Param(name: Text)              extends Directive(name)
    case Fixed(name: Text, value: Text) extends Directive(name)

  private val directives: List[(Char, Directive)] = List(
    '⧆' -> Directive.Fixed("displaystyle", "true"),
    '⧄' -> Directive.Fixed("displaystyle", "false"),
    '⌄' -> Directive.Param("scriptlevel"),
    '◻' -> Directive.Fixed("display", "block"),
    '▭' -> Directive.Fixed("display", "inline"),
    '●' -> Directive.Param("mathcolor"),
    '▨' -> Directive.Param("mathbackground"),
    '⟑' -> Directive.Param("mathsize"),
    '⦱' -> Directive.Fixed("mathvariant", "normal"),
    '⊩' -> Directive.Fixed("dir", "ltr"),
    '⫣' -> Directive.Fixed("dir", "rtl"),
    '⊰' -> Directive.Fixed("form", "prefix"),
    '⊹' -> Directive.Fixed("form", "infix"),
    '⊱' -> Directive.Fixed("form", "postfix"),
    '∥' -> Directive.Fixed("fence", "true"),
    '∤' -> Directive.Fixed("fence", "false"),
    '▮' -> Directive.Fixed("separator", "true"),
    '▯' -> Directive.Fixed("separator", "false"),
    '⇿' -> Directive.Fixed("stretchy", "true"),
    '↮' -> Directive.Fixed("stretchy", "false"),
    '⋈' -> Directive.Fixed("symmetric", "true"),
    '⋊' -> Directive.Fixed("symmetric", "false"),
    '◆' -> Directive.Fixed("largeop", "true"),
    '◇' -> Directive.Fixed("largeop", "false"),
    '⧳' -> Directive.Fixed("movablelimits", "true"),
    '⧯' -> Directive.Fixed("movablelimits", "false"),
    '⧔' -> Directive.Param("lspace"),
    '⧕' -> Directive.Param("rspace"),
    '⟰' -> Directive.Param("maxsize"),
    '⟱' -> Directive.Param("minsize"),
    '↔' -> Directive.Param("width"),
    '⍏' -> Directive.Param("height"),
    '⍖' -> Directive.Param("depth"),
    '↕' -> Directive.Param("voffset"),
    '═' -> Directive.Param("linethickness"),
    '◠' -> Directive.Fixed("accent", "true"),
    '⌢' -> Directive.Fixed("accent", "false"),
    '◡' -> Directive.Fixed("accentunder", "true"),
    '⌣' -> Directive.Fixed("accentunder", "false"),
    '⚙' -> Directive.Param("actiontype"))

  private def directive(char: Char): Optional[Directive] =
    directives.reap { case (glyph, entry) if glyph == char => entry }

  def parse(input: Text)(using Tactic[Ergo.Error]): Math =
    Parser(input, Iterator.empty).parseTop()

  // Parses an interpolated `ergo""` literal: the `parts` are joined with a hole
  // sentinel, and each hole yields the corresponding already-encoded `atoms` node
  // as a single atom, in left-to-right order.
  def interpolate(parts: Seq[Text], atoms: Seq[Mathml])(using Tactic[Ergo.Error]): Math =
    Parser(parts.mkString(Hole.tt), Iterator.from(atoms.iterator))
    . parseTop()

  // Parse-or-throw, gated by `Unsafe`, for the `ergo""` interpolator's generated code, which
  // has already established at expansion that the literal is well-formed.
  def unsafeInterpolate(parts: Seq[Text], atoms: Seq[Mathml])(using erased unsafe: Unsafe): Math =
    unsafely(interpolate(parts, atoms))

  // ── Serialisation: an archimedes `Math` tree → ergo shorthand text ──────────
  //
  // Emits the ergo-expressible subset of Presentation MathML (the elements Ergo
  // has structural syntax for, plus every MathML Core attribute as a directive).
  // An element outside that subset — e.g. `<mtext>`, `<mspace>`, `<mstyle>` — has
  // no ergo form and raises `Ergo.Error`. The root `<math>`'s own attributes are
  // not representable and are dropped.

  private val special: Set[Char] =
    Set('(', ')', '[', ']', '{', '}', '⟨', '⟩', '↗', '↘', '↑', '↓', '/', '√', '⋱', '⋯', '⋮')

  def serialize(math: Math)(using Tactic[Ergo.Error]): Text = t"(${sequence(math.contents)})"

  private def group(core: Text): Text = t"($core)"

  private def operand(node: Mathml)(using Tactic[Ergo.Error]): Text = emit(node, true)

  private def rowOf(nodes: List[Mathml]): Mathml = nodes match
    case one :: Nil => one
    case many       => Mrow(many)

  // Joins a juxtaposed run, inserting a space only where two tokens would
  // otherwise merge (letter+letter into one `<mi>`, or digit+digit into one `<mn>`).
  private def sequence(nodes: List[Mathml])(using Tactic[Ergo.Error]): Text =
    val parts: List[Text] = nodes.map(emit(_, false)).filter(!_.nil)

    parts.fold[Text](""): (acc: Text, next: Text) =>
      if acc.nil then next
      else if merges(Primitive.charAt(acc, acc.length - 1), Primitive.charAt(next, 0))
      then t"$acc $next"
      else t"$acc$next"

  private def merges(left: Char, right: Char): Boolean =
    left.letter && right.letter || left.digit && right.digit

  // Wraps a compound in the grouping bracket when it is used as an operand or
  // carries attributes (so trailing directives bind to the whole unit).
  private def finish(core: Text, attributes: List[(Text, Text)], asOperand: Boolean, safe: Boolean)
  :   Text =

    if !attributes.nil then t"${group(core)}${directivesFor(attributes)}"
    else if asOperand && !safe then group(core)
    else core

  private def emit(node: Mathml, asOperand: Boolean)(using Tactic[Ergo.Error]): Text = node match
    case Mo(value, attributes) if value.length == 1 && special(Primitive.charAt(value, 0)) =>
      t"${group(value)}${directivesFor(attributes)}"

    case Mi(value, attributes) => t"$value${directivesFor(attributes)}"
    case Mn(value, attributes) => t"$value${directivesFor(attributes)}"
    case Mo(value, attributes) => t"$value${directivesFor(attributes)}"

    case Msqrt(contents, attributes) =>
      finish(t"√${operand(rowOf(contents))}", attributes, asOperand, true)

    case Mroot(base, index, attributes) =>
      finish(t"${operand(index)}√${operand(base)}", attributes, asOperand, true)

    case table: Mtable => finish(serializeTable(table), table.attributes, asOperand, true)

    case Mrow(contents, attributes) => finish(sequence(contents), attributes, asOperand, false)

    case Mfrac(numerator, denominator, attributes) =>
      finish(t"${operand(numerator)}/${operand(denominator)}", attributes, asOperand, false)

    case Msub(base, sub, attributes) =>
      finish(t"${operand(base)}↘${operand(sub)}", attributes, asOperand, false)

    case Msup(base, sup, attributes) =>
      finish(t"${operand(base)}↗${operand(sup)}", attributes, asOperand, false)

    case Msubsup(base, sub, sup, attributes) =>
      finish(t"${operand(base)}↘${operand(sub)}↗${operand(sup)}", attributes, asOperand, false)

    case Munder(base, under, attributes) =>
      val kept = accentless(attributes, under, "accentunder")
      finish(t"${operand(base)}↓${operand(under)}", kept, asOperand, false)

    case Mover(base, over, attributes) =>
      val kept = accentless(attributes, over, "accent")
      finish(t"${operand(base)}↑${operand(over)}", kept, asOperand, false)

    case Munderover(base, under, over, attributes) =>
      val kept = accentless(accentless(attributes, under, "accentunder"), over, "accent")
      finish(t"${operand(base)}↓${operand(under)}↑${operand(over)}", kept, asOperand, false)

    case other => abort(Ergo.Error(Ergo.Error.Reason.Unsupported(other.label)))

  // A `↑`/`↓` script that is a single `<mo>` re-acquires its accent on parsing, so
  // the corresponding accent attribute is implied and not emitted.
  private def accentless(attributes: List[(Text, Text)], script: Mathml, name: Text)
  :   List[(Text, Text)] =

    script match
      case _: Mo => attributes.filter(_ != (name, "true"))
      case _     => attributes

  private def serializeTable(table: Mtable)(using Tactic[Ergo.Error]): Text =
    val rows: List[List[Text]] =
      table.contents.sweep:
        case Mtr(cells, _) => cells.map(cellText)

    if rows.size == 1 then
      // The guard makes the row present; the default is unreachable.
      val row = rows.head.lay("")(_.join)
      t"$RowVec($row)"
    else if rows.all(_.size == 1) then
      // Likewise, each row is known to hold exactly one cell.
      val column = rows.map(_.head.or("")).join
      t"$ColVec($column)"
    else
      val body = rows.map { cells => group(cells.join) }.join
      t"$Matrix($body)"

  private def cellText(node: Mathml)(using Tactic[Ergo.Error]): Text = node match
    case Mtd(contents, _) => group(sequence(contents))
    case other            => group(emit(other, false))

  private def directivesFor(attributes: List[(Text, Text)]): Text =
    attributes.map { case (name, value) => directiveText(name, value) }
    . sweep { case text: Text => text }.join

  // Prefers a `Fixed` glyph matching both attribute and value (enums/booleans);
  // otherwise a `Param` glyph for the attribute, with the value in brackets.
  private def directiveText(name: Text, value: Text): Optional[Text] =
    directives.reap:
      case (glyph, Directive.Fixed(n, v)) if n == name && v == value => glyph.show
      case (glyph, Directive.Param(n)) if n == name                  => t"$glyph($value)"

  private class Parser(s: String, holes: Iterator[Mathml]^)(using Tactic[Ergo.Error])
  extends scala.caps.Stateful:
    private var pos = 0
    private var open = '('
    private var close = ')'

    private def peek: Char = if pos < s.length then Primitive.charAt(s, pos) else '\u0000'

    private def peekAt(offset: Int): Char =
      if pos + offset < s.length then Primitive.charAt(s, pos + offset) else ' '

    private update def advance(): Char =
      val c = peek
      pos += 1
      c

    private update def skipSpaces(): Unit =
      while pos < s.length && Primitive.charAt(s, pos) == ' ' do pos += 1

    private def fail(reason: Ergo.Error.Reason): Nothing =
      abort(Ergo.Error(reason, pos))

    // Consumes the closing bracket of a group, which must be next.
    private update def closeGroup(): Unit =
      if peek != close then fail(Ergo.Error.Reason.Unclosed(close))
      advance()

    // Consumes the opening bracket of the body that must follow `introducer`.
    private update def openBody(introducer: Char): Unit =
      if peek != open then fail(Ergo.Error.Reason.MissingBody(introducer))
      advance()

    update def parseTop(): Math =
      if Primitive.isEmpty(s) then fail(Ergo.Error.Reason.Empty)
      open = Primitive.charAt(s, 0)
      if !pairs.contains(open) then fail(Ergo.Error.Reason.BadOpener(open))

      close = pairs(open)

      parseGroup() match
        case Mrow(nodes, _) => Math(nodes)
        case other          => Math(List(other))

    // Consumes `open … close`, returning the inner sequence (unwrapped if single).
    private update def parseGroup(): Mathml =
      advance()
      val inner = parseSequence()
      skipSpaces()
      closeGroup()
      inner

    // Juxtaposition — the loosest binding; a run of fraction-level terms → Mrow.
    private update def parseSequence(): Mathml =
      var terms: List[Mathml] = Nil
      skipSpaces()

      while pos < s.length && peek != close do
        terms = parseFraction() :: terms
        skipSpaces()

      terms.reverse match
        case one :: Nil => one
        case many       => Mrow(many)

    private update def parseFraction(): Mathml =
      var left = parseScripts()
      skipSpaces()

      while peek == '/' do
        advance()
        left = Mfrac(left, parseScripts())
        skipSpaces()

      left

    private update def parseScripts(): Mathml =
      val base = parsePrimary()
      var sub, sup, under, over: Optional[Mathml] = Unset
      var scanning = true

      while scanning do
        skipSpaces()

        peek match
          case Sup if sup.absent     => advance(); sup = parsePrimary()
          case Sub if sub.absent     => advance(); sub = parsePrimary()
          case Over if over.absent   => advance(); over = parsePrimary()
          case Under if under.absent => advance(); under = parsePrimary()
          case _                     => scanning = false

      // An `↑`/`↓` script that is a single `Mo` (a bar/hat/vec-style mark) is an
      // accent; an identifier or group is an ordinary limit.
      def accent(script: Mathml, name: Text): List[(Text, Text)] = script match
        case _: Mo => List(name -> "true")
        case _     => Nil

      val limited = (under, over) match
        case (Unset, Unset) => base

        case (u, Unset) =>
          val script = u.or(base)
          Munder(base, script, accent(script, "accentunder"))

        case (Unset, o) =>
          val script = o.or(base)
          Mover(base, script, accent(script, "accent"))

        case (u, o) =>
          val below = u.or(base)
          val above = o.or(base)

          Munderover(base, below, above,
            accent(below, "accentunder") + accent(above, "accent"))

      (sub, sup) match
        case (Unset, Unset) => limited
        case (b, Unset)     => Msub(limited, b.or(limited))
        case (Unset, p)     => Msup(limited, p.or(limited))
        case (b, p)         => Msubsup(limited, b.or(limited), p.or(limited))

    // A primary is a unit plus any postfix attribute directives bound to it.
    private update def parsePrimary(): Mathml = withDirectives(parseUnit())

    // Reads `open … close` as a raw attribute value (its content is not parsed).
    private update def readValue(): Text =
      advance() // open
      val start = pos
      var depth = 1

      while pos < s.length && depth > 0 do
        val ch = Primitive.charAt(s, pos)
        if ch == open then depth += 1 else if ch == close then depth -= 1
        if depth > 0 then pos += 1

      val raw = Primitive.substring(s, start, pos)
      closeGroup()
      raw

    private update def withDirectives(unit: Mathml): Mathml =
      var attributes: List[(Text, Text)] = Nil
      var scanning = true

      while scanning do
        directive(peek) match
          case Directive.Param(name) =>
            if peekAt(1) == open then { advance(); attributes = (name -> readValue()) :: attributes }
            else scanning = false

          case Directive.Fixed(name, value) =>
            advance()
            attributes = (name -> value) :: attributes

          case _ =>
            scanning = false

      applyAttributes(unit, attributes.reverse)

    private def applyAttributes(node: Mathml, extra: List[(Text, Text)]): Mathml =
      if extra.nil then node else node match
        case n: Mi         => n.copy(attributes = n.attributes + extra)
        case n: Mn         => n.copy(attributes = n.attributes + extra)
        case n: Mo         => n.copy(attributes = n.attributes + extra)
        case n: Mrow       => n.copy(attributes = n.attributes + extra)
        case n: Mfrac      => n.copy(attributes = n.attributes + extra)
        case n: Msqrt      => n.copy(attributes = n.attributes + extra)
        case n: Mroot      => n.copy(attributes = n.attributes + extra)
        case n: Msub       => n.copy(attributes = n.attributes + extra)
        case n: Msup       => n.copy(attributes = n.attributes + extra)
        case n: Msubsup    => n.copy(attributes = n.attributes + extra)
        case n: Munder     => n.copy(attributes = n.attributes + extra)
        case n: Mover      => n.copy(attributes = n.attributes + extra)
        case n: Munderover => n.copy(attributes = n.attributes + extra)
        case n: Mtable     => n.copy(attributes = n.attributes + extra)
        case other         => Mrow(List(other), extra)

    private update def parseUnit(): Mathml =
      skipSpaces()
      val c = peek

      if c == Hole then
        advance()
        holes.seek(_ => true)(throw java.util.NoSuchElementException())(identity(_))
      else if c == open then
        rooted(parseGroup())
      else if c == Radical then
        advance()
        Msqrt(parsePrimary())
      else if c == Matrix then
        parseMatrix()
      else if c == RowVec then
        parseVector(row = true)
      else if c == ColVec then
        parseVector(row = false)
      else if c.letter then
        val start = pos
        while pos < s.length && Primitive.charAt(s, pos).letter do pos += 1
        rooted(Mi(Primitive.substring(s, start, pos)))
      else if c.digit then
        val start = pos

        while pos < s.length && (Primitive.charAt(s, pos).digit ||
          Primitive.charAt(s, pos) == '.' && pos + 1 < s.length &&
          Primitive.charAt(s, pos + 1).digit)
        do pos += 1

        rooted(Mn(Primitive.substring(s, start, pos)))
      else if c == '\u0000' then
        fail(Ergo.Error.Reason.UnexpectedEnd)
      else
        // a content glyph, or an operator glyph degraded for want of an operand
        advance()
        Mo(c.show)

    // If a `√` immediately follows an atom/group (no space), that atom is the
    // index of a root: `3√x` = Mroot(x, 3).
    private update def rooted(index: Mathml): Mathml =
      if peek == Radical then { advance(); Mroot(parsePrimary(), index) } else index

    // Consumes the self-delimiting body `open <group>… close` that follows an
    // introducer, returning the parsed child groups. A body with no nested
    // groups is treated as a single element (so `⋯(a)` is a one-cell vector).
    private update def parseBody(introducer: Char): List[Mathml] =
      openBody(introducer)
      var items: List[Mathml] = Nil
      while peek == open do items = parseGroup() :: items
      if items.nil && peek != close then items = parseSequence() :: items
      skipSpaces()
      closeGroup()
      items.reverse

    private update def parseVector(row: Boolean): Mathml =
      val introducer = advance()
      val tds = parseBody(introducer).map(Mtd(_))
      if row then Mtable(Mtr(tds*)) else Mtable(tds.map(Mtr(_))*)

    private update def parseMatrix(): Mathml =
      val introducer = advance()
      openBody(introducer)
      var rows: List[Mathml] = Nil

      while peek == open do
        advance() // row-group open
        var cells: List[Mathml] = Nil
        while peek == open do cells = parseGroup() :: cells

        // A row group with no nested cell-groups is a single-cell row.
        if cells.nil && peek != close then cells = parseSequence() :: cells
        skipSpaces()
        closeGroup()
        rows = Mtr(cells.reverse.map { cell => Mtd(cell) }*) :: rows

      skipSpaces()
      closeGroup()
      Mtable(rows.reverse*)

  // Ergo.Error → Ergo.Error
  object Error:
    enum Reason(val number: Int) extends Clarification derives Discernible:
      case Empty                    extends Reason(1)
      case BadOpener(char: Char)    extends Reason(2)
      case Unclosed(expected: Char) extends Reason(3)
      case UnexpectedEnd            extends Reason(4)
      case MissingBody(char: Char)  extends Reason(5)
      case Unsupported(label: Text) extends Reason(6)

    given communicable: Reason is Communicable =
      case Reason.Empty              => m"the expression was empty"
      case Reason.BadOpener(char)    => m"the expression must start with a bracket, not $char"
      case Reason.Unclosed(expected) => m"a group was not closed with $expected"
      case Reason.UnexpectedEnd      => m"the expression ended unexpectedly"
      case Reason.MissingBody(char)  => m"the $char introducer must be followed by a group"
      case Reason.Unsupported(label) => m"the <$label> element has no ergo representation"

  // `offset` is the character position within the parsed input at which the error was detected,
  // or -1 when unavailable (the serialization path, which has no cursor).
  case class Error(reason: Ergo.Error.Reason, offset: Int = -1)(using Diagnostics)
  extends fulminate.Error(129, 2, reason.number)
    ( m"the ergo expression could not be parsed because $reason" )
