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
package dissonance

import anticipation.*
import contingency.*
import denominative.*
import fulminate.*
import rudiments.*
import vacuous.*

import Redraft.Error.Reason
import murmuration.to
import proscenium.dysasymptotics.linearSize
import rudiments.sortingAlgorithms.timsort

object Redraft:

  enum Directive derives Discernible:
    case Keep(line: Text)
    case Add(line: Text)
    case Cut(line: Text)
    case Mark(line: Text, insert: Boolean)

  case class Anomaly(line: Int, text: Text, reason: Reason) derives Discernible

  enum Context:
    case Minimal, Full
    case Fixed(lines: Int)

  private def marker(text: Text): Boolean =
    val s = text

    s == "+" || s == "-" || s == "<" || s == ">" || Primitive.startsWith(s, "+ ") ||
      Primitive.startsWith(s, "- ") ||
      Primitive.startsWith(s, "< ") || Primitive.startsWith(s, "> ")

  private def needsEscape(text: Text): Boolean = marker(text) || Primitive.startsWith(text, "\\")

  private def payload(text: Text): Text =
    (if Primitive.length(text) >= 2 then Primitive.substring(text, 2) else "")

  def parse(lines: Chain[Text]): Redraft =
    val directives = lines.map: line =>
      val s = line

      if s == "+" || Primitive.startsWith(s, "+ ") then Directive.Mark(payload(line), insert = true)
      else if s == "-" || Primitive.startsWith(s, "- ")
      then Directive.Mark(payload(line), insert = false)
      else if s == ">" || Primitive.startsWith(s, "> ") then Directive.Add(payload(line))
      else if s == "<" || Primitive.startsWith(s, "< ") then Directive.Cut(payload(line))
      else if Primitive.startsWith(s, "\\") then Directive.Keep(Primitive.substring(s, 1))
      else Directive.Keep(line)

    // `Redraft` is a varargs case class, so its constructor takes a stdlib `Seq`.
    Redraft(directives*)

  private def render1(directive: Directive): Text = directive match
    case Directive.Keep(line)        => if needsEscape(line) then ("\\"+line) else line
    case Directive.Add(line)         => "> "+line
    case Directive.Cut(line)         => "< "+line
    case Directive.Mark(line, true)  => "+ "+line
    case Directive.Mark(line, false) => "- "+line

  private case class Matcher(text: Text, index: Int, line: Int)

  private def analyze
    ( directives: List[Directive],
      original:   Sequence[Text],
      compare:    (Text, Text) -> Boolean )
  :   (List[Diff.Edit[Text] & Retained], List[Anomaly]) =

    val n = original.size

    // Every read below is guarded by an explicit `< n` (or `>= 0`) test in the loop that makes
    // it, so a single stdlib view of the original serves them all rather than a bounds proof
    // threaded through each one.
    val lines = original.stdlib

    def seek(from: Int, text: Text): Int =
      var j = from
      while j < n && !compare(lines(j), text) do j += 1
      if j < n then j else -1

    var cursor = 0
    var right = 0
    // Every edit is constructed with its line (from `original` or the directive itself), so each
    // is minted `Retained` at construction.
    var edits: List[Diff.Edit[Text] & Retained] = Nil
    var matchers: List[Matcher] = Nil
    var anomalies: List[Anomaly] = Nil

    def keepUpTo(target: Int): Unit =
      var k = cursor

      while k < target do
        edits = Diff.Par(k, right, lines(k)).retained :: edits
        right += 1
        k += 1

      cursor = target

    def keep(index: Int, text: Text, line: Int): Unit =
      keepUpTo(index)
      edits = Diff.Par(index, right, lines(index)).retained :: edits
      matchers = Matcher(text, index, line) :: matchers
      right += 1
      cursor = index + 1

    def cut(index: Int, text: Text, line: Int): Unit =
      keepUpTo(index)
      edits = Diff.Del(index, lines(index)).retained :: edits
      matchers = Matcher(text, index, line) :: matchers
      cursor = index + 1

    def add(text: Text): Unit =
      edits = Diff.Ins(right, text).retained :: edits
      right += 1

    directives.indexed.each: (directive, ordinal) =>
      val line = ordinal.n0

      directive match
        case Directive.Keep(text) =>
          val index = seek(cursor, text)

          if index < 0 then anomalies = Anomaly(line, text, Reason.NoMatch) :: anomalies
          else keep(index, text, line)

        case Directive.Add(text) =>
          add(text)

        case Directive.Cut(text) =>
          val index = seek(cursor, text)

          if index < 0 then anomalies = Anomaly(line, text, Reason.NoMatch) :: anomalies
          else cut(index, text, line)

        case Directive.Mark(load, insert) =>
          val literal = (if insert then "+ " else "- ")+load
          val contextIndex = seek(cursor, literal)
          val editIndex = if insert then cursor else seek(cursor, load)
          val contextViable = contextIndex >= 0
          val editViable = insert || editIndex >= 0

          if contextViable && editViable
          then anomalies = Anomaly(line, literal, Reason.Ambiguous) :: anomalies
          else if contextViable then keep(contextIndex, literal, line)
          else if editViable then (if insert then add(load) else cut(editIndex, load, line))
          else anomalies = Anomaly(line, literal, Reason.NoMatch) :: anomalies

    keepUpTo(n)

    val ordered = matchers.reverse

    // Rightmost greedy alignment of the same matcher texts; where it disagrees with the leftmost
    // alignment, the matcher is under-anchored.
    @tailrec
    def alignRight(todo: List[Matcher], limit: Int, acc: List[Int]): Optional[List[Int]] =
      todo match
        case Nil => acc

        case matcher :: rest =>
          var j = limit
          while j >= 0 && !compare(lines(j), matcher.text) do j -= 1
          if j < 0 then Unset else alignRight(rest, j - 1, j :: acc)

    alignRight(ordered.reverse, n - 1, Nil).let: rightmost =>
      ordered.zip(rightmost).each: (matcher, rightIndex) =>
        if matcher.index != rightIndex
        then anomalies = Anomaly(matcher.line, matcher.text, Reason.Unanchored) :: anomalies

    (edits.reverse, anomalies.order(_.line))

  // Demands a `Retained` diff: rendering reproduces every kept and deleted line verbatim, so
  // presence is required in the type rather than vouched for edit-by-edit.
  def render(diff: Diff[Text] & Retained, context: Context): Redraft =
    val edits: List[Diff.Edit[Text] & Retained] = diff.retentions

    val original: Sequence[Text] = edits.bind: edit =>
      edit.absolve match
        case Diff.Par(_, _, _) | Diff.Del(_, _) => List(edit.kept)
        case Diff.Ins(_, _)                     => List[Text]()

    . to[Sequence]

    val full: List[Directive] = edits.bind: edit =>
      edit.absolve match
        case Diff.Par(_, _, _)  => List(Directive.Keep(edit.kept))
        case Diff.Del(_, _)     => List(Directive.Mark(edit.kept, insert = false))
        case Diff.Ins(_, value) => List(Directive.Mark(value, insert = true))

    // Promote any ambiguous primary `+`/`-` marker to the forced `>`/`<` spelling.
    def deambiguate(directives: List[Directive]): List[Directive] =
      val ambiguous =

        analyze(directives, original, _ == _)(1).sweep:
          case Anomaly(line, _, Reason.Ambiguous) => line

        . to[Set]

      if ambiguous.nil then directives
      else deambiguate:
        directives.indexed.map: (directive, ordinal) =>
          val index = ordinal.n0

          if !ambiguous.has(index) then directive else directive match
            case Directive.Mark(load, true)  => Directive.Add(load)
            case Directive.Mark(load, false) => Directive.Cut(load)
            case other                       => other

    val resolved = deambiguate(full)

    context match
      case Context.Full     => Redraft(resolved*)
      case Context.Fixed(k) => Redraft(trim(resolved, k)*)

      case Context.Minimal =>
        Redraft(minimize(resolved, original, diff.patch(original).to[List])*)

  private def trim(directives: List[Directive], k: Int): List[Directive] =
    val flags = directives.map { case Directive.Keep(_) => false; case _ => true }
    val keep = flags.to[Array]
    val n = keep.length

    def near(index: Int): Boolean =
      (1 to k).exists: d =>
        (index - d >= 0 && keep.readUnchecked(index - d)) ||
          (index + d < n && keep.readUnchecked(index + d))

    directives.indexed
    . filter: (directive, ordinal) => !directive.isInstanceOf[Directive.Keep] || near(ordinal.n0)
    . map(_(0))

  private def minimize
    ( directives: List[Directive], original: Sequence[Text], target: List[Text] )
  :   List[Directive] =

    // The greedy minimization walks the directives by position, repeatedly, so they are
    // materialized once into an indexable array; every index below comes from `indices`.
    val array = directives.to[Array]
    val indices: List[Int] = array.extent.tabulate(_.n0).to[List]
    val dropped = scala.collection.mutable.Set[Int]()

    def remaining: List[Directive] =
      indices.filter(!dropped.has(_)).map(array.readUnchecked(_))

    def valid(candidate: List[Directive]): Boolean =
      val (edits, anomalies) = analyze(candidate, original, _ == _)
      anomalies.nil && Diff(edits*).patch(original).to[List] == target

    val changes = indices.filter(!array.readUnchecked(_).isInstanceOf[Directive.Keep])

    def distance(index: Int): Int =
      if changes.nil then 0 else changes.fuse(Int.MaxValue)(state.min((next - index).abs))

    val order =
      indices
      . filter(array.readUnchecked(_).isInstanceOf[Directive.Keep])
      . order: index => -distance(index)

    order.each: index =>
      dropped += index
      if !valid(remaining) then dropped -= index

    remaining

  // RedraftError → Redraft.Error
  object Error:
    object Reason:
      given communicable: Reason is Communicable =
        case NoMatch    => m"no matching line could be found in the original"
        case Ambiguous  => m"the change could be interpreted in more than one way"
        case Unanchored => m"there is not enough context to locate the change unambiguously"

    enum Reason(val number: Int) extends Clarification derives Discernible:
      case NoMatch    extends Reason(1)
      case Ambiguous  extends Reason(2)
      case Unanchored extends Reason(3)

  case class Error(line: Int, text: Text, reason: Redraft.Error.Reason)(using Diagnostics)
  extends fulminate.Error(78, 2, reason.number)
    ( m"the redraft could not be applied at line $line ($text) because $reason" )

case class Redraft(directives: Redraft.Directive*) derives Discernible:
  def serialize: Chain[Text] = directives.map(Redraft.render1).to(Chain)

  def resolve(original: Sequence[Text], compare: (Text, Text) -> Boolean = _ == _)
  :   Diff[Text] & Retained raises Redraft.Error =

    val (edits, anomalies) = Redraft.analyze(directives.to(List), original, compare)

    anomalies match
      case anomaly :: _ => abort(Redraft.Error(anomaly.line, anomaly.text, anomaly.reason))
      case Nil          => Diff(edits*).retained

  def verify(original: Sequence[Text], compare: (Text, Text) -> Boolean = _ == _)
  :   List[Redraft.Anomaly] =

    Redraft.analyze(directives.to(List), original, compare)(1)

  def patch(original: Sequence[Text], compare: (Text, Text) -> Boolean = _ == _)
  :   Chain[Text] raises Redraft.Error =

    resolve(original, compare).patch(original)
