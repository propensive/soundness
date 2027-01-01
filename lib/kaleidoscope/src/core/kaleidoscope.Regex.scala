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
package kaleidoscope

import java.util.regex as jur

import scala.language.experimental.pureFunctions

import anticipation.*
import contingency.*
import denominative.*
import fulminate.*
import praxinoscope.*
import prepositional.*
import rudiments.*
import vacuous.*

import Regex.Error.Reason.*
import murmuration.to

object Regex:
  // Each cache is a registry behind a lock, and not an immutable map in an atomic cell: a
  // program may compile any number of patterns as it runs, and each one added to an immutable
  // map would copy the map.
  private val cache: Registry.Shared[String, jur.Pattern] = Registry.Shared()

  // The compiled form of a pattern. Two threads may both compile one which is new, and
  // either's is as good as the other's.
  private[kaleidoscope] def compiled(pattern: String): jur.Pattern =
    cache(_.at(pattern)).or:
      val made = jur.Pattern.compile(pattern).nn
      cache(_.establish(pattern)(made))

  // Compile-time backend selector for the `r""` and `g""` interpolators: the macro summons a
  // `Regex.Backend[Re2]` during expansion, so `import regexBackends.re2` switches a literal to the
  // praxinoscope RE2 engine, and its absence defaults to `java.util.regex`. The givens are
  // `inline` markers, erased at runtime.
  sealed trait Backend[form]

  object Engine:
    private val motifs: Registry.Shared[String, Motif] = Registry.Shared()

    // The praxinoscope form of `regex`, by its rendered pattern. Every `Regex in Re2` was
    // admitted to the cache when it was made: an `r"…"` literal compiled under
    // `regexBackends.re2` by its expansion, and a `Regex` retagged at runtime by `re2`, which
    // parses it then; a pattern absent here is a defect, not an input error.
    private[kaleidoscope] def motif(regex: Regex): Motif =
      val pattern: Text = regex.plainPattern

      motifs(_.at(pattern)).or:
        panic(m"the pattern $pattern was never admitted for the RE2 engine")

    // Pre-seeds the cache with a Motif staged at compile time, so an `r"…"` literal compiled
    // under `regexBackends.re2` never parses or compiles its pattern at runtime.
    private[kaleidoscope] def install(motif: Motif): Unit =
      val key = motif.pattern
      motifs: registry => if !registry.defines(key) then registry(key) = motif

    // The praxinoscope form of a group's body within an admitted pattern, cached like the
    // whole: a sub-expression of a pattern in the RE2 subset is in the subset too, so a body
    // which does not parse is a defect of the admission.
    private def compile(pattern: Text): Motif =
      motifs(_.at(pattern)).or:
        val made = safely(Motif.parse(pattern)).or(panic(m"the group body $pattern is not RE2"))
        motifs(_.establish(pattern)(made))

    // `Re2`'s companion sits below this library, so per issue #1632 the instance lives in the
    // typeclass companion. It bridges to praxinoscope: the pattern is re-rendered with a plain
    // parenthesis around every group (`plainPattern`), and `captureIndices` maps kaleidoscope's
    // capture groups onto praxinoscope's paren-ordered group numbers.
    given re2: Re2 is Regex.Engine:
      def matches(regex: Regex, text: Text)(using scanner: Scanner^): Boolean =
        scanner.nextStart match
          case index: Int =>
            motif(regex).slots(text, Ordinal.zerary(index), false).lay(false): slots =>
              scanner.nextStart = slots.readUnchecked(0) + 1
              scanner.matchEnd = slots.readUnchecked(1)
              true

          case _ =>
            motif(regex).matches(text)

      def seek(regex: Regex, input: Text, start: Ordinal): Optional[Interval] =
        motif(regex).slots(input, start, false).let: slots =>
          Interval.zerary(slots.readUnchecked(0), slots.readUnchecked(1))

      def search(regex: Regex, input: Text, start: Ordinal, overlap: Boolean): Chain[Interval] =
        val compiled = motif(regex)

        // Restarting from `end + 1` (not `end`) after a non-overlapping match reproduces the
        // `JavaBaseRegex` engine's behaviour exactly, including its skipping of
        // immediately-adjacent matches. Positions advance over the raw slot bounds, since an empty
        // match's `Interval` does not record where it occurred.
        def recur(from: Int): Chain[Interval] =
          if from > Primitive.length(input) then Chain() else
            compiled.slots(input, Ordinal.zerary(from), false).lay(Chain()): slots =>
              val next = if overlap then slots.readUnchecked(0) + 1 else slots.readUnchecked(1) + 1
              Interval.zerary(slots.readUnchecked(0), slots.readUnchecked(1)) #:: recur(next)

        recur(start.n0)


      private[kaleidoscope] def matchGroups(regex: Regex, text: Text)(using scanner: Scanner^)
      :   Option[Array[List[Text | Char] | Optional[Text | Char]]^{}] =

        val compiled = motif(regex)

        val found = scanner.nextStart match
          case index: Int => compiled.slots(text, Ordinal.zerary(index), false)
          case _          => compiled.slots(text)

        found.let: slots =>
          scanner.nextStart match
            case started: Int =>
              scanner.nextStart = slots.readUnchecked(0) + 1
              scanner.matchEnd = slots.readUnchecked(1)

            case _ =>
              ()

          // The praxinoscope analogue of the `JavaBaseRegex` engine's sub-scan: a repeating group's
          // span covers all its iterations, so the group's body is matched repeatedly over the span
          // to recover each iteration.
          def rescan(body: Text, region: Text): List[Text] =
            val sub = compile(body)

            def recur(from: Int, results: List[Text]): List[Text] =
              if from > Primitive.length(region) then results.reverse else
                sub.slots(region, Ordinal.zerary(from), false).lay(results.reverse): bounds =>
                  val first = bounds.readUnchecked(0)
                  val last = bounds.readUnchecked(1)
                  val skip = if last > first then last else last + 1
                  recur(skip, Primitive.substring(region, first, last) :: results)

            recur(0, Nil)


          def recur
            ( todo:    List[Regex.Group],
              indices: List[Int],
              values:  List[Optional[Text | Char] | List[Text | Char]] )
          :   List[Optional[Text | Char] | List[Text | Char]] =

            (todo, indices) match
              case (group :: groups, index :: rest) =>
                val first = slots.readUnchecked(2*index)
                val last = slots.readUnchecked(2*index + 1)
                val matched = if first < 0 then "" else Primitive.substring(text, first, last)
                val optional = group.quantifier == Regex.Quantifier.Between(0, 1)

                val value: Optional[Text | Char] | List[Text | Char] =
                  if group.charMatcher then
                    if group.quantifier.unitary then
                      Primitive.charAt(matched, 0)
                    else if optional then
                      if Primitive.length(matched) > 0 then Primitive.charAt(matched, 0) else Unset
                    else
                      Primitive.toCharArray(matched).iterator.to(List)
                  else if group.quantifier.unitary then
                    matched
                  else
                    val body = Primitive.substring(regex.pattern, group.start, group.end)
                    if optional then rescan(body, matched).head else rescan(body, matched)

                recur(groups, rest, value :: values)

              case _ =>
                values

          val values = recur(regex.captureGroups, regex.captureIndices, Nil)
          Some(values.reverse.to[Array])

        . or(None)

  // A matching backend, selected by the `Form` refinement of the `Regex` it operates on:
  // `Regex in JavaBaseRegex` dispatches to `java.util.regex` and `Regex in Re2` to praxinoscope.
  // The `JavaBaseRegex` instance lives in `JavaBaseRegex`'s companion; `Re2`'s companion is below
  // this library, so its instance lives in this trait's companion instead (issue #1632).
  trait Engine:
    type Self

    def matches(regex: Regex, text: Text)(using Scanner^): Boolean
    def seek(regex: Regex, input: Text, start: Ordinal): Optional[Interval]
    def search(regex: Regex, input: Text, start: Ordinal, overlap: Boolean): Chain[Interval]

    private[kaleidoscope] def matchGroups(regex: Regex, text: Text)(using Scanner^)
    :   Option[Array[List[Text | Char] | Optional[Text | Char]]^{}]

  enum Greed derives Discernible:
    case Greedy, Reluctant, Possessive

    def serialize: Text = this match
      case Greedy     => ""
      case Reluctant  => "?"
      case Possessive => "+"

  enum Quantifier derives Discernible:
    case Exactly(start: Int)
    case AtLeast(start: Int)
    case Between(start: Int, end: Int)

    def serialize: Text = this match
      case Exactly(1)          => ""
      case Exactly(start)      => s"{$start}"
      case AtLeast(1)          => "+"
      case AtLeast(0)          => "*"
      case AtLeast(start)      => s"{$start,}"
      case Between(0, 1)       => "?"
      case Between(start, end) => s"{$start,$end}"

    def unitary: Boolean = this == Exactly(1)

  case class Group
    ( start:      Int,
      end:        Int,
      outerEnd:   Int,
      groups:     List[Group] = Nil,
      quantifier: Quantifier  = Quantifier.Exactly(1),
      greed:      Greed       = Greed.Greedy,
      capture:    Boolean     = false,
      charClass:  Boolean     = false,
      singleChar: Boolean     = false ) derives Discernible:

    def outerStart: Int = if singleChar && !charClass then start else (start - 1).max(0)

    def allGroups: List[Regex.Group] = groups.bind: group =>
      (group :: group.allGroups): List[Regex.Group]

    def captureGroups: List[Regex.Group] = allGroups.filter(_.capture)
    def charMatcher: Boolean = charClass || singleChar

    def serialize(pattern: Text, index: Int, named: Boolean): (Int, Text) =
      if charClass then
        val groupName = if capture && named then s"?<g$index>" else ""

        if quantifier.unitary
        then (index, s"($groupName[${Primitive.substring(pattern, start, end)}])")

        else
          val chars = Primitive.substring(pattern, start, end)
          (index, s"($groupName[$chars]${quantifier.serialize}${greed.serialize})")
      else if singleChar then
        val groupName = if capture && named then s"?<g$index>" else ""
        val token = Primitive.substring(pattern, start, end)

        if quantifier.unitary then (index, s"($groupName$token)")
        else (index, s"($groupName$token${quantifier.serialize}${greed.serialize})")
      else
        val (index2, subpattern) =
          Regex.makePattern(pattern, groups, start, "", end, index, named)

        val groupName = if capture && named then s"?<g$index>" else ""

        if quantifier.unitary then (index2, s"($groupName$subpattern)")
        else (index2, s"($groupName($subpattern)${quantifier.serialize}${greed.serialize})")

  // The gated construction: `parts` has already been validated by the macro that produced it, so
  // the parse cannot fail -- an assertion the signature makes rather than the type system. An
  // `apply` cannot carry the `unsafe` prefix its gate requires, so it is named instead.
  def unsafeFrom(parts: List[String])(using erased unsafe: Unsafe): Regex =
    unsafely(parse(parts))

  def apply(text: Text): Regex in JavaBaseRegex raises Regex.Error = parse(List(text))

  def parse(parts: List[Text]): Regex in JavaBaseRegex raises Regex.Error =
    def validStart(part: Text): Boolean =
      val str = part

      Primitive.startsWith(str, "(") || Primitive.startsWith(str, "[") ||
        Primitive.startsWith(str, ".") ||
        ( Primitive.length(str) >= 2 && Primitive.charAt(str, 0) == '\\' &&
          Primitive.indexOf("dDwWsS", Primitive.charAt(str, 1)) >= 0 )

    parts.absolve match
      case head :: tail =>
        if !tail.all(validStart) then abort(Regex.Error(0, ExpectedGroup))

    def captures(todo: List[Text], last: Int, done: Pool[Int]^): Unit = todo match
      case Nil => ()

      case head :: tail =>
        done.add(last)
        captures(tail, last + Primitive.length(head), done)

    val captured: Set[Int] =
      parts match
        case head :: tail if !tail.nil =>
          val pool = Pool[Int]()
          captures(tail, head.size, pool)
          Set.freeze(pool)

        case _ =>
          Set()

    val text: Text = parts.stdlib.mkString

    var index: Int = 0

    def current(): Char =
      if index >= Primitive.length(text) then '\u0000' else Primitive.charAt(text, index)

    extension [value](value: value) def adv(): value = value.also { index += 1 }

    def greed(): Greed = current() match
      case '?' => Greed.Reluctant.adv()
      case '+' => Greed.Possessive.adv()
      case _   => Greed.Greedy

    def quantifier(): Quantifier = current() match
      case '\u0000' => Quantifier.Exactly(1)
      case '*'      => Quantifier.AtLeast(0).adv()
      case '+'      => Quantifier.AtLeast(1).adv()
      case '?'      => Quantifier.Between(0, 1).adv()

      case '{' =>
        index += 1
        val n = number(true)

        val quantifier = current() match
          case '}' =>
            Quantifier.Exactly(n)

          case ',' =>
            index += 1

            if current() == '}' then Quantifier.AtLeast(n)
            else number(false) match
              case 0 =>
                abort(Regex.Error(index - 1, ZeroMaximum))

              case m =>
                if m < n then abort(Regex.Error(index - 1, BadRepetition))
                else Quantifier.Between(n, m)

          case _ =>
            abort(Regex.Error(index, UnexpectedChar))

        if current() != '}' then abort(Regex.Error(index, UnexpectedChar)) else quantifier.adv()

      case _ =>
        Quantifier.Exactly(1)

    @tailrec
    def number(required: Boolean, count: Int = 0, first: Boolean = true): Int = current() match
      case '\u0000' => abort(Regex.Error(index, IncompleteRepetition))

      case ch if ch.isDigit =>
        index += 1
        number(required, count*10 + (ch - '0').toInt, false)

      case ',' =>
        if !required then abort(Regex.Error(index, UnexpectedChar)) else count

      case '}' =>
        if first && required then abort(Regex.Error(index, UnexpectedChar)) else count

      case other =>
        abort(Regex.Error(index, UnexpectedChar))


    def group(start: Int, children: List[Group], top: Boolean, escape: Boolean, charClass: Boolean)
    :   Group =

      current() match
        case '\u0000' =>
          if !top then abort(Regex.Error(index, UnclosedGroup))

          Group(start, index, (index + 1).min(Primitive.length(text)), children.reverse,
              Quantifier.Exactly(1), Greed.Greedy, captured.has(start - 1), false)

        case '.' if !escape && !charClass && captured.has(index) =>
          val groupStart = index
          index += 1
          val tokenEnd = index
          val q = quantifier()
          val g = greed()

          val newGroup = Group(groupStart, tokenEnd, index, Nil, q, g, true, false, true)
          group(start, newGroup :: children, top, false, false)

        case '\\' if !escape && !charClass && captured.has(index) &&
          index + 1 < Primitive.length(text) &&
          Primitive.indexOf("dDwWsS", Primitive.charAt(text, index + 1)) >= 0 =>

          val groupStart = index
          index += 2
          val tokenEnd = index
          val q = quantifier()
          val g = greed()

          val newGroup = Group(groupStart, tokenEnd, index, Nil, q, g, true, false, true)
          group(start, newGroup :: children, top, false, false)

        case '\\' =>
          index += 1
          group(start, children, top, !escape, charClass)

        case char if escape =>
          index += 1
          group(start, children, top, false, charClass)

        case '[' if !charClass =>
          index += 1
          group(start, group(index, Nil, false, false, true) :: children, top, false, false)

        case ']' if charClass =>
          if index - 1 == start then abort(Regex.Error(index, EmptyCharClass))
          index += 1
          if top then abort(Regex.Error(index - 1, NotInGroup))
          val end = index - 1
          val quantifier2 = quantifier()
          val greed2 = greed()

          Group(start, end, index, Nil, quantifier2, greed2, captured.has(start - 1), true)

        case char if charClass =>
          index += 1
          group(start, children, top, false, charClass)

        case '(' =>
          index += 1
          group(start, group(index, Nil, false, false, false) :: children, top, false, false)

        case ')' =>
          index += 1
          if top then abort(Regex.Error(index - 1, NotInGroup))
          val end = index - 1
          val quantifier2 = quantifier()
          val greed2 = greed()

          Group
            ( start,
              end,
              index,
              children.reverse,
              quantifier2,
              greed2,
              captured.has(start - 1),
              false )

        case _ =>
          index += 1
          group(start, children, top, false, charClass)


    val mainGroup = group(0, Nil, true, false, false)

    def check(groups: List[Group], canCapture: Boolean): Unit =
      groups.each: group =>
        if !canCapture && group.capture then abort(Regex.Error(group.start - 1, Uncapturable))
        check(group.groups, canCapture && group.quantifier.unitary)

    check(mainGroup.groups, true)

    Regex(text, mainGroup.groups).to[JavaBaseRegex]


  def makePattern
    ( pattern: Text,
      todo:    List[Group],
      last:    Int,
      text:    Text,
      end:     Int,
      index:   Int,
      named:   Boolean = true )
  :   (Int, Text) =

    todo match
      case Nil => (index, (text+Primitive.substring(pattern, last, end)))

      case head :: tail =>
        val (index2, subpattern) = head.serialize(pattern, index, named)
        val partial = text+Primitive.substring(pattern, last, head.outerStart)+subpattern.nn
        val index3 = if head.capture then index2 + 1 else index2

        makePattern(pattern, tail, head.outerEnd, partial, end, index3, named)

  // RegexError → Regex.Error
  object Error:
    object Reason:
      given communicable: Reason is Communicable =
        case UnclosedGroup => m"a capturing group was not closed"

        case ExpectedGroup =>
          m"a capturing group was expected immediately following an extractor"

        case BadRepetition =>
          m"the maximum number of repetitions is less than the minimum"

        case Uncapturable =>
          m"a capturing group inside a repeating group can not be extracted"

        case UnexpectedChar =>
          m"the repetition range contained an unexpected character"

        case NotInGroup =>
          m"a closing parenthesis was found without a corresponding opening parenthesis"

        case IncompleteRepetition =>
          m"the repetition range was not closed"

        case InvalidPattern =>
          m"the pattern was invalid"

        case UnclosedEscape =>
          m"nothing followed the escape character `\\`"

        case EmptyCharClass =>
          m"the character class is empty"

        case ZeroMaximum =>
          m"the maximum number of repetitions must be greater than zero"

    enum Reason(val number: Int) extends Clarification derives Discernible:
      case UnclosedGroup       extends Reason(1)
      case ExpectedGroup       extends Reason(2)
      case BadRepetition       extends Reason(3)
      case Uncapturable        extends Reason(4)
      case UnexpectedChar      extends Reason(5)
      case NotInGroup          extends Reason(6)
      case IncompleteRepetition extends Reason(7)
      case InvalidPattern      extends Reason(8)
      case UnclosedEscape      extends Reason(9)
      case EmptyCharClass      extends Reason(10)
      case ZeroMaximum         extends Reason(11)

  case class Error(index: Int, reason: Regex.Error.Reason)(using Diagnostics)
  extends fulminate.Error(34, 1, reason.number)
    ( m"the regular expression could not be parsed because $reason at $index" ) derives Discernible

case class Regex(pattern: Text, groups: List[Regex.Group]) extends Formal derives Discernible:
  // A retag alone: an engine which validates its patterns (RE2) admits them through its own
  // method, `re2`, so that every `Regex in Re2` has been checked against its subset.
  private[kaleidoscope] def to[form: Regex.Engine]: Regex in form =
    Universal.cast[Regex in form](this)

  // This regex for the RE2 engine, parsed into its praxinoscope form now, so that a pattern
  // outside the RE2 subset is raised here rather than at its first use.
  def re2: Regex in Re2 raises Motif.Error =
    Regex.Engine.install(Motif.parse(plainPattern))
    to[Re2]

  def unapply(text: Text)(using engine: Form is Regex.Engine): Boolean =
    engine.matches(this, text)(using Scanner(Unset))

  // Matching operations are methods rather than extensions so they cannot collide with the
  // generic collection extensions of the same names in the `soundness` package; the engine
  // resolves from the `Form` refinement, so a `Regex in Re2` can never silently fall back to
  // `java.util.regex`.
  def matches(text: Text)(using scanner: Scanner^, engine: Form is Regex.Engine): Boolean =
    engine.matches(this, text)

  def seek(input: Text, start: Ordinal = Prim)(using engine: Form is Regex.Engine)
  :   Optional[Interval] =

    engine.seek(this, input, start)

  def search(input: Text, start: Ordinal = Prim, overlap: Boolean = false)
    ( using engine: Form is Regex.Engine )
  :   Chain[Interval] =

    engine.search(this, input, start, overlap)

  lazy val capturePattern: Text =
    Regex.makePattern(pattern, groups, 0, "", Primitive.length(pattern), 0)(1)

  // The pattern re-rendered with a plain `(…)` around every group, which is how it is handed to
  // praxinoscope: RE2 syntax has no named groups, so capture groups are identified by paren
  // order via `captureIndices` instead.
  private[kaleidoscope] lazy val plainPattern: Text =
    Regex.makePattern(pattern, groups, 0, "", Primitive.length(pattern), 0, false)(1)

  // For each capture group (in `captureGroups` order), the 1-based index of its outer
  // parenthesis in `plainPattern`, mirroring the paren-emission order of `Group.serialize`: one
  // paren per group, plus an inner one for a quantified non-character group.
  private[kaleidoscope] lazy val captureIndices: List[Int] =
    var indices: List[Int] = Nil
    var parens: Int = 0

    def walk(groups: List[Regex.Group]): Unit =
      groups.each: group =>
        parens += 1
        if group.capture then indices = parens :: indices
        if !group.charMatcher && !group.quantifier.unitary then parens += 1
        if !group.charMatcher then walk(group.groups)

    walk(groups)
    indices.reverse

  // Containment analyses are available only on RE2-tagged values, whose lack of backreferences
  // and lookaround is what makes the question decidable.
  def subsumes(that: Regex in Re2)(using Form =:= Re2): Boolean raises Motif.Error =
    Regex.Engine.motif(this).subsumes(Regex.Engine.motif(that))

  def intersects(that: Regex in Re2)(using Form =:= Re2): Boolean raises Motif.Error =
    Regex.Engine.motif(this).intersects(Regex.Engine.motif(that))

  def allGroups: List[Regex.Group] = groups.bind: group =>
    (group :: group.allGroups): List[Regex.Group]

  def captureGroups: List[Regex.Group] = allGroups.filter(_.capture)

  private[kaleidoscope] lazy val javaPattern: jur.Pattern =
    Regex.compiled(capturePattern)

package regexBackends:
  given javaBaseRegex: Regex.Backend[JavaBaseRegex] = new Regex.Backend[JavaBaseRegex] {}
  given re2: Regex.Backend[Re2] = new Regex.Backend[Re2] {}
