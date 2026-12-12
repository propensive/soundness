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
package gossamer

import java.lang as jl
import java.net.{URLEncoder, URLDecoder}
import java.nio.charset.StandardCharsets
import java.util.regex as jur

import scala.collection.mutable as scm
import scala.compiletime
import scala.language.experimental.pureFunctions
import scala.reflect
import scala.reflect.*

import anticipation.*
import denominative.*
import hieroglyph.*
import hypotenuse.*
import kaleidoscope.*
import prepositional.*
import rudiments.*
import spectacular.*
import symbolism.*
import vacuous.*
import Textual.concatenable

export gossamer.internal.opaques.{Ascii, Grapheme}

inline def append[textual: Textual, value](using builder: Builder[textual] aka "builder")
  ( value: value )
:   Unit =

  // The explicit import outranks the deindexing `apply`, which would otherwise shadow the
  // `Tagged` unwrapping.

  inline value match
    case text: Text => builder().append(textual.apply(text))
    case char: Char => builder().append(char)
    case other      => provide[textual.Show[value]](builder().append(textual.show(value)))


inline def appendln[textual: Textual, value](using builder: Builder[textual] aka "builder")
  ( value: value )
:   Unit =

  append[textual, value](value)
  builder().append('\n')


inline def builder[value](using value: value aka "builder"): value =
  value()

extension (module: Array.type)
  def build[element: ClassTag](size: Int)(lambda: scala.Array[element]^ => Unit)
  :   Array[element]^{} =

    val array = Array.allocate[element](size)
    lambda(array.raw)
    Array.freeze(array)

extension [textual](self: Builder[textual])
  // The content of this builder once `block` has run, with the builder contextually available to
  // it as `builder`, for `append` and `appendln`.
  def build(block: Builder[textual] aka "builder" ?=> Unit): textual =
    // A `Builder` accumulates mutable state, so under capture checking it is a capability. It is
    // used only synchronously within `build` (the block cannot outlive this frame), so it is
    // laundered to a pure `Builder[textual]` rather than threading `^` through the whole builder
    // DSL (`append`/`appendln`/`builder`).
    // [live-view] builder laundered to pure Builder for DSL block
    val builder: Builder[textual] = scala.caps.unsafe.unsafeAssumePure(self)
    block(using builder.aka["builder"])
    self()

extension (module: Text.type)
  def build(block: TextBuilder aka "builder" ?=> Unit): Text =
    val builder = TextBuilder()
    block(using builder.aka["builder"])
    builder()

  def ascii(bytes: Data): Text = new String(Array.unsafeJvm(bytes), StandardCharsets.US_ASCII).tt

  def fill(length: Int)(lambda: Int => Char): Text =
    val buffer = Array.scribe[Char](length): scribe =>
      _ => scribe.iterate: index => scribe(index) = lambda(index.n0)

    String(Array.unsafeJvm(buffer)).tt

extension (inline context: StringContext)
  transparent inline def txt(inline parts: Any*): Text =
    ${gossamer.internal.txt('context, 'parts)}

  transparent inline def t(inline parts: Any*): Text =
    ${gossamer.internal.t('context, 'parts)}

extension (context: StringContext)
  def t = SimpleTExtractor(context.parts.head.tt)

extension (bytes: Data)
  def utf8: Text = String(Array.unsafeJvm(bytes), StandardCharsets.UTF_8).tt
  def utf16: Text = String(Array.unsafeJvm(bytes), StandardCharsets.UTF_16).tt
  def ascii: Text = String(Array.unsafeJvm(bytes), StandardCharsets.US_ASCII).tt

  // Printable Unicode Encoding
  def pue: Text =
    bytes.remap: b =>
      val i = b&0xff
      (if i%0x80 <= 0x20 || i == 0x7f then i + 0x100 else i).toChar

    . stdlib.mkString.tt

extension [textual](text: textual)
  // Cutting yields at least one piece — the text after the last delimiter, or the whole text
  // when the delimiter never occurs — so the result carries the `Populated` proof and its
  // `head`/`last` are total. Every `Cuttable` instance keeps that invariant for a positive
  // limit (trailing empty pieces are kept, as `String.split` does with a positive limit); a
  // limit of zero or less is read as unlimited rather than as `split`'s zero, which drops
  // trailing empties and can leave nothing.
  def cut[delimiter](delimiter: delimiter, limit: Int = Int.MaxValue)
    ( using cuttable: textual is Cuttable by delimiter )
  :   List[textual] { type Occupied = true } =

    Universal.cast[List[textual] { type Occupied = true }]:
      // The proof is spelt as a refinement of the list rather than `& Populated` (the same type,
      // one subtype further down): pattern inference binds `case List(a, b) =>` on a refinement
      // but approximates an intersection scrutinee's element to `Any`.
      cuttable.cut(text, delimiter, if limit <= 0 then Int.MaxValue else limit)

// One `Traversable`-driven block serves every receiver: the native shapes (`List`, `Chain`,
// `Sequence`, …) through their own instances, and external `Iterable`s through the blanket
// `Traversable.iterable` given. A separate `Iterable[textual]` block cannot coexist with this
// one: for an `Iterable` receiver both would apply (via that same blanket given), and overload
// resolution reports an ambiguity rather than preferring the more specific receiver. The
// `Textual` instance is a trailing `using` clause, not a context bound: a context bound on
// `textual` is committed before `traversable` has pinned `textual`, mis-selecting a given.
extension [self, textual](words: self)
  ( using traversable: self is Traversable by textual )
  ( using instance: textual is Textual { type Result = Char } )
  def pascal: textual = traversable.traverse(words).map(_.lower.capitalize).to[List].join
  def camel: textual = words.pascal.uncapitalize
  def snake: textual = words.join(instance.apply("_".tt))
  def kebab: textual = words.join(instance.apply("-".tt))
  def dotted: textual = words.join(instance.apply(".".tt))
  def spaced: textual = words.join(instance.apply(" ".tt))

// The ordinal-bounded `before`/`upto`/`from`/`after` now live in `rudiments`, alongside the
// other generic positional operations over `Segmentable` and `Countable`.

// Whether a textual value begins or ends with a text: asked of its plain text. A factory, like
// `reversibleTextual` below and for its reason; each textual type publishes `given … is
// Affixable by Text = affixableTextual` in its own companion, and `Text` has its own.
def affixableTextual[textual](using textual0: textual is Textual): textual is Affixable by Text =
  new Affixable:
    type Self = textual
    type Operand = Text
    def starts(text: textual, prefix: Text): Boolean = textual0.text(text).s.startsWith(prefix.s)
    def ends(text: textual, suffix: Text): Boolean = textual0.text(text).s.endsWith(suffix.s)

// A textual value reverses to its own type. Exposed as a factory rather than a blanket given
// because `Reversible`'s companion (in `rudiments`) cannot reference `Textual`, so a generic given
// would not be in implicit scope; each textual type instead publishes `given … is Reversible =
// reversibleTextual` in its own companion (e.g. `Teletype`), which keeps the single `rudiments`
// `reverse` serving both text and collections with no competing extension at the umbrella.
def reversibleTextual[textual](using textual0: textual is Textual)
:   textual is Reversible { type Result = textual } =

  new Reversible:
    type Self = textual
    type Result = textual

    def reverse(text: textual): textual =
      val n = textual0.length(text)
      val builder = textual0.builder(n)
      var index = n - 1

      while index >= 0 do
        builder.append(textual0.single(textual0.access(text, index.z)))
        index -= 1

      builder()

// A textual value traverses its own elements. A factory for the same reason as
// `reversibleTextual` above: each textual type publishes `given … is Traversable by <Result> =
// traversableTextual` in its own companion, which is what makes the generic predicate forms of
// `keep` and `skip` (in `rudiments`) serve it — traversal finds the boundary, and the rebuild
// goes through `segment`, so styled texts stay styled.
def traversableTextual[textual](using textual0: textual is Textual)
:   textual is Traversable { type Operand = textual0.Result } =

  new Traversable:
    type Self = textual
    type Operand = textual0.Result

    def traverse(text: textual): Iterator[Operand]^ =
      Iterator.range(0, textual0.length(text)).map: index => textual0.access(text, index.z)

extension [textual: Textual as instance](text: textual)
  inline def length: Int = textual.length(text)
  def plain: Text = textual.text(text)

  // Spreads the words of the text across `width` columns. The space left over once the words
  // are counted is shared among the gaps between them as evenly as it divides: gap `n` of `g`
  // ends where `n/g` of the space has been used, so the wider gaps are spread along the line,
  // not gathered at one end. A gap is never narrower than one space, so a text too long for
  // the width comes back with single spaces, and a single word comes back alone.
  def justify(width: Int): textual =
    val words = text.words
    // The words of the line are counted once, to share the space among the gaps.
    import dysasymptotics.linearSize
    val gaps = words.size - 1

    def extent(todo: List[textual], total: Int): Int = todo match
      case word :: more => extent(more, total + textual.length(word))
      case _            => total

    val spare = (width - extent(words, 0)).max(gaps)

    def recur(todo: List[textual], gap: Int, result: textual): textual = todo match
      case word :: more =>
        val spaces = gap*spare/gaps - (gap - 1)*spare/gaps
        recur(more, gap + 1, result+instance.apply(t" "*spaces)+word)

      case _ =>
        result

    words match
      case word :: more => recur(more, 1, word)
      case _            => text

  def slices(size: Int): List[textual] =
    val length = text.length

    List.tabulate[textual]((length - 1)/size + 1): i =>
      text.segment((i*size).z thru ((i + 1)*size).min(length).u)

  // `keep`, `skip`, `snip` and now `tail` are no longer defined here: the generic positional
  // operations in `rudiments`, over `Segmentable` and `Countable`, serve every textual type
  // through the instances `Textual` extends.
  inline def init: textual = text.skip(1, Rtl)

  def chars: Array[Char]^{} = Array.unsafeFrozen(textual.text(text).s.toCharArray.nn)

  def punch(n: Ordinal): (textual, textual) =
    (text.segment(Prim till n), text.segment((n + 1) till text.limit))

  def contains(substring: Text): Boolean = textual.indexOf(text, substring).present

  def search[form: Regex.Engine](regex: Regex in form, overlap: Boolean = false): Chain[textual] =
    regex.search(textual.text(text), overlap = overlap).map(text.segment(_))

  inline def extract[value](inline start: Ordinal = Prim)
    ( inline lambda: Scanner^ ?=> textual ~> value )
  :   Chain[value] =

    $ {
        gossamer.internal.extractMacro[textual, value]
          ( 'text, 'start, 'lambda, '{compiletime.summonInline[textual is Textual]} )
      }

  // `offsetOf` returns the index (`Ordinal`) at which `substring` first occurs. It
  // is distinct from the generic `Traversable` `seek`/`where`, which act on
  // individual elements via a predicate, and from `Textual.indexOf`, the codec-
  // level primitive it delegates to. For regex matches, use `search`.
  def offsetOf(substring: Text, bidi: Bidi = Ltr): Optional[Ordinal] = bidi match
    case Ltr => textual.indexOf(text, substring)
    case Rtl => if substring.nil then Unset else textual.lastIndexOf(text, substring)

  // Formerly `count(substring)`: as a generic-receiver extension it committed without falling
  // through (the hazard that once kept `zip` out of `soundness`), blocking the collections'
  // `count` in any file importing gossamer, so the substring-occurrence counter takes its own
  // name.
  // Not `count`: extension ambiguity is decided from the receiver alone, before arguments are
  // considered, so a generic-receiver `count` here blocks the collections' `count(predicate)` in
  // every file importing gossamer — and no argument-side evidence (`CanEqual`, or even `<:<`,
  // which cannot exist for a lambda) removes this candidate from the ambiguity.
  def tally(substring: Text): Int =
    if substring.nil then 0 else
      def recur(start: Ordinal, total: Int): Int =
        textual.indexOf(text, substring, start).lay(total): found =>
          recur(found + substring.length, total + 1)

      recur(Prim, 0)

  def words: List[textual] = text.cut(" ".tt)
  def lines: List[textual] = text.cut("\n".tt)
  def unkebab: List[textual] = text.cut("-".tt)
  def unsnake: List[textual] = text.cut("_".tt)

  // `starts` and `ends` are murmuration's, through `Affixable`: a textual type's instance is
  // `affixableTextual`, published in its companion.
  def chomp(affix: Text, bidi: Bidi = Ltr): textual = bidi match
    case Ltr => if textual.text(text).starts(affix) then text.skip(affix.length) else text
    case Rtl => if textual.text(text).ends(affix) then text.skip(affix.length, Rtl) else text

extension [textual: Textual { type Result = Char } as instance](text: textual)
  inline def lower: textual = textual.map(text)(_.toLower)
  inline def upper: textual = textual.map(text)(_.toUpper)

  def broken(predicate: (Char, Char) => Boolean, break: Char = '\u200b'): textual =
    val breakText = instance.apply(break.show)
    val builder = textual.builder()

    @tailrec
    def recur(from: Ordinal = Prim, index: Ordinal = Sec): textual =
      if index >= text.limit - 1 then
        builder.append(text.from(from))
        builder()
      else
        if !predicate(textual.access(text, index - 1), textual.access(text, index))
        then recur(from, index + 1)
        else
          builder.append(text.segment(from till index))
          builder.append(breakText)
          recur(index, index + 1)

    recur()

  def capitalize: textual = textual.concat(text.keep(1).upper, text.after(Prim))
  def uncapitalize: textual = textual.concat(text.keep(1).lower, text.after(Prim))

  def contains(char: Char): Boolean = textual.indexOf(text, char.show).present

  inline def trim: textual =
    val start = text.pinpoint(!_.isWhitespace).or(text.limit - 1)
    val end = text.pinpoint(!_.isWhitespace, bidi = Rtl).or(Prim)
    text.segment(start thru end)

  // Not `skip(_.isWhitespace, bidi)`: `pinpoint` reaches the boundary by direct access, where
  // the generic `skip` would traverse.
  def trim(bidi: Bidi): textual = bidi match
    case Ltr => text.pinpoint(!_.isWhitespace).lay(textual.empty)(text.from(_))
    case Rtl => text.pinpoint(!_.isWhitespace, bidi = Rtl).lay(textual.empty)(text.upto(_))

  def pinpoint(predicate: Char => Boolean, start: Optional[Ordinal] = Unset, bidi: Bidi = Ltr)
  :   Optional[Ordinal] =

    val step: Int = bidi match
      case Ltr => 1
      case Rtl => -1

    val first: Ordinal = bidi match
      case Ltr => start.or(Prim)
      case Rtl => start.or(text.length.limit - 1)

    def recur(ordinal: Ordinal): Optional[Ordinal] =
      if ordinal >= text.limit || ordinal < Prim then Unset
      else if predicate(textual.access(text, ordinal)) then ordinal
      else recur(ordinal + step)

    recur(first)

  // The predicate forms of `before`/`upto`/`snip` now live in `rudiments` with the other
  // generic positional operations, generalized from characters to any traversable element.
  def tr(lambda: Char => Char): textual = textual.map(text)(lambda)

  def erase(chars: Char*): textual =
    val set = chars.to[Set]

    textual.builder().build:
      textual.map(text): char =>
        if !set.has(char) then append(char)
        char

  // The predicate form of `count` now comes from the generic collections operation, which
  // serves every `Traversable` textual type; only the substring form above is textual.

  def blank: Boolean = text.pinpoint(!_.isWhitespace).absent

  def pad(length: Int, bidi: Bidi = Ltr, char: Char = ' ')(using Text is Measurable): textual =
    val current = text.plain.metrics

    if current >= length then text else
      val padSize = length - current
      val builder = textual.builder(text.length + padSize)

      bidi match
        case Ltr =>
          builder.append(text)

          repeat(padSize):
            builder.append(char)

        case Rtl =>
          repeat(padSize):
            builder.append(char)

          builder.append(text)

      builder()

  def center(length: Int, char: Char = ' ')(using Text is Measurable): textual =
    text.pad((length + text.plain.metrics)/2, char = char).pad(length, Rtl, char = char)

  def fit(length: Int, bidi: Bidi = Ltr, char: Char = ' ')(using Text is Measurable): textual =
    bidi match
      case Ltr => text.pad(length, bidi, char).keep(length, Ltr)
      case Rtl => text.pad(length, bidi, char).keep(length, Rtl)

  def uncamel: List[textual] =
    def recur(text: textual): List[textual] =
      text.pinpoint(_.isUpper, Sec).lay(List(text.lower)): index =>
        text.before(index).lower :: recur(text.from(index))

    recur(text)

  inline def tr(from: Char, to: Char): textual =
    textual.map(text): char => if char == from then to else char

  inline def ossify: textual = text.tr(' ', ' ')

  // Extension method is applied explicitly because it appears ambiguous otherwise
  inline def subscripts: textual = textual.map(text)(_.subscript.or(' '))
  inline def superscripts: textual = textual.map(text)(_.superscript.or(' '))

package proximities:
  given jaroProximity: (sensitivity: CaseSensitivity) => Proximity by Double = (left, right) =>
    if left == right then 1.0 else
      val maxDist: Int = left.length.max(right.length)/2 - 1
      val found1 = new scm.BitSet(left.length)
      val found2 = new scm.BitSet(right.length)

      @tailrec
      def recur(i: Int, j: Int, matches: Int): Int =
        if i >= left.length then matches else
          if j >= (i + maxDist + 1).min(right.length)
          then recur(i + 1, (i + 1 - maxDist).max(0), matches)
          else if sensitivity.compare(left.s.charAt(i), right.s.charAt(j)) && !found2(j) then
            found1(i) = true
            found2(j) = true
            recur(i + 1, (i + 1 - maxDist).max(0), matches + 1)
          else
            recur(i, j + 1, matches)

      val matches = recur(0, 0, 0)

      def transform(i: Int, j: Int, count: Int): Int =
        if i >= left.length then count else if found1(i) then
          def next(j: Int): Int = if found2(j) then j else next(j + 1)
          val j2 = next(j)

          transform(i + 1,
                j2 + 1,
                if sensitivity.compare(left.s.charAt(i), right.s.charAt(j2))
                then count
                else count + 1)

        else
          transform(i + 1, j, count)

      val count = transform(0, 0, 0)

      if matches == 0 then 0.0 else
        ( matches.toDouble/left.length + matches.toDouble/right.length +
          (matches - count/2.0)/matches ) /
          3

  given prefixProximity: (sensitivity: CaseSensitivity) => Proximity by Int = (left, right) =>
    val limit = left.length.min(right.length)

    def recur(index: Int = 0): Int = if index >= limit then index else
      if sensitivity.compare(left.s.charAt(index), right.s.charAt(index))
      then recur(index + 1)
      else index

    recur()

  given jaroWinklerProximity: CaseSensitivity => Proximity by Double = (left, right) =>
    val scale = 0.1
    val distance = jaroProximity.distance(left, right)
    distance + scale*prefixProximity.distance(left, right).min(4)*(1.0 - distance)

  given levenshteinProximity: (sensitivity: CaseSensitivity)
  =>  (Proximity { type Triangulable = true }) by Int =

    (left, right) =>
      val m = left.s.length
      val n = right.length
      val old = Array.allocate[Int](n + 1)
      val dist = Array.allocate[Int](n + 1)
      var j = 1

      while j <= n do
        old(j) = old.readUnchecked(j - 1) + 1
        j += 1

      var i = 1

      while i <= m do
        dist(0) = old.readUnchecked(0) + 1
        j = 1

        while j <= n do
          val c =
            if sensitivity.compare(left.s.charAt(i - 1), right.s.charAt(j - 1)) then 0 else 1

          dist(j) =
            (old.readUnchecked(j - 1) + c)
            . min(old.readUnchecked(j) + 1)
            . min(dist.readUnchecked(j - 1) + 1)
          j += 1

        old.place(dist, 0, 0, n + 1)
        i += 1

      if m == 0 then n else dist.readUnchecked(n)

  given normalizedLevenshteinProximity: CaseSensitivity => Proximity by Double =
    (left, right) =>
      val span = left.length.max(right.length)
      if span == 0 then 0.0 else levenshteinProximity.distance(left, right).toDouble/span

extension (text: Text)
  def sub(from: Text, to: Text): Text =
    text.subPattern(jur.Pattern.compile(jur.Pattern.quote(from.s)).nn, to, Int.MaxValue, true)

  def sub(from: Text, to: Text, count: Int): Text =
    text.subPattern(jur.Pattern.compile(jur.Pattern.quote(from.s)).nn, to, count, true)

  def sub(from: Regex, to: Text): Text =
    text.subPattern(jur.Pattern.compile(from.pattern.s).nn, to, Int.MaxValue, false)

  def sub(from: Regex, to: Text, count: Int): Text =
    text.subPattern(jur.Pattern.compile(from.pattern.s).nn, to, count, false)

  // A literal replacement is quoted so that `\` and `$` are inserted verbatim; a regex
  // substitution keeps them, so that `$1` refers to the first group.
  private def subPattern(pattern: jur.Pattern, to: Text, count: Int, literal: Boolean): Text =
    if count <= 0 then text else
      val matcher = pattern.matcher(text.s).nn
      val builder = jl.StringBuilder()
      val replacement = if literal then jur.Matcher.quoteReplacement(to.s).nn else to.s
      var n = 0

      while n < count && matcher.find() do
        matcher.appendReplacement(builder, replacement)
        n += 1

      matcher.appendTail(builder)
      String(builder).tt

  inline def urlEncode: Text = URLEncoder.encode(text.s, "UTF-8").nn.tt
  inline def urlDecode: Text = URLDecoder.decode(text.s, "UTF-8").nn.tt
  inline def punycode: Text = java.net.IDN.toASCII(text.s).nn.tt
  inline def sysData: Array[Byte]^{} = Codepage.system.encode(text)

  inline def fuzzy[result]
    ( inline threshold: Double = Double.PositiveInfinity )
    ( inline cases: Text ~> result )
  :   result =

    $ {
        gossamer.internal.fuzzyMacro[result]
          ( 'text,
            'threshold,
            'cases,
            '{compiletime.summonInline[Proximity { type Operand = Double }]} )
      }

  def proximity(other: Text)(using proximity: Proximity): proximity.Operand =
    proximity.distance(text, other)

extension (iarray: Array[Char]^{}) def text: Text = String(Array.unsafeJvm(iarray)).tt

// One `Joinable.Source`-driven block serves every receiver: the native shapes (`List`,
// `Chain`, `Sequence`, `Set`, the frozen array, …) and external `Iterable`s through
// `Traversable`. A single generic block is load-bearing: a
// competing receiver-specific block of the same name would make every receiver ambiguous,
// because overload specificity cannot compare extension alternatives whose clause shapes
// differ. Joining forces the whole stream, which is the caller's intent here, and a `Set`'s
// join order is its iteration order, which the caller accepts by joining.
//
// What `join` produces is decided by `Joinable.Assembly`: elements that are themselves
// `Joinable` (text, messages, collections) join into one of them, with separators of that
// type, and anything else has its separators interleaved into a rebuilt collection of the
// receiver's shape. The assembly's `textual >: element` recovers the widening the old
// covariant `List[textual]` receiver performed (joining a `List[Name[CssClass]]` as `Text`),
// and the evidence stays on the *extension* clause so its search pins the result from the
// element alone, before a call site's expected type can over-widen it (`join` in
// `Optional[Text]` position must not infer `Unset | Text`). It follows `source` as a `using`
// clause, not a context bound: a context bound is committed before `source` has pinned the
// element, mis-selecting a given.
extension [self, element, result](values: self)
  ( using source: self is Joinable.Source by element )
  ( using assembly: self is Joinable.Assembly by element to result )
  def join: result = assembly.assemble(source.traverse(values))

  def join(separator: assembly.Part): result =
    assembly.assemble(separated(source.traverse(values), separator))

  def join(left: assembly.Part, separator: assembly.Part, right: assembly.Part): result =
    val parts = separated(source.traverse(values), separator)
    assembly.assemble(Iterator(left).concat(parts).concat(Iterator(right)))

  def join(separator: assembly.Part, penultimate: assembly.Part): result =
    assembly.assemble(penultimately(separator, penultimate))

  def join
    ( left:        assembly.Part,
      separator:   assembly.Part,
      penultimate: assembly.Part,
      right:       assembly.Part )
  :   result =

    assembly.assemble
      ( Iterator(left).concat(penultimately(separator, penultimate)).concat(Iterator(right)) )

  // The elements with `separator` between each adjacent pair.
  private def separated(consume elements: Iterator[assembly.Part]^, separator: assembly.Part)
  :   Iterator[assembly.Part]^ =

    elements.flatMap { element => List(separator, element) }.skip(1)

  // The parts of the receiver with `separator` between each pair of elements except the
  // last, which `penultimate` precedes: `one, two and three`.
  private def penultimately(separator: assembly.Part, penultimate: assembly.Part)
  :   Iterator[assembly.Part]^ =

    val elements: Sequence[assembly.Part] = source.traverse(values).to[Sequence]

    elements.size match
      case 0 => Iterator.empty
      case 1 => elements.iterator.keep(1)

      case n =>
        val leading: Iterator[assembly.Part]^ = separated(elements.iterator.keep(n - 1), separator)
        val trailing: Iterator[assembly.Part]^ = elements.iterator.skip(n - 1)
        val middle: Iterator[assembly.Part]^ = Iterator[assembly.Part](penultimate)

        val result: Iterator[assembly.Part]^ =
          leading.concat[assembly.Part](middle).concat[assembly.Part](trailing)

        result

package decimalConverters:
  given javaDecimalConverter: DecimalConverter:
    def decimalize(double: Double): Text = Text(double)

package caseSensitivity:
  given caseSensitive: CaseSensitivity = _ == _
  given caseInsensitive: CaseSensitivity = _.majuscule == _.majuscule

  given smartCase: CaseSensitivity = (left, right) =>
    left == right || left.isLower && left.majuscule == right

// Lexically-scoped by necessity, with a library-qualified name: neither `Comparable`'s nor
// `Text`'s companion can see gossamer, so this cannot live in implicit scope. It fires only
// when a `Collation` is in scope, making `Text` sortable exactly when a sort order has been
// chosen (issue #575).
given collationComparable: (collation: Collation) => Text is Comparable =
  (left, right) => collation.compare(left, right)

package collations:
  // Dictionary order: the root table of the Unicode Collation Algorithm (UTS #10),
  // non-ignorable, with three levels. Language-specific orderings tailor this table.
  given unicodeCollation: Collation:
    def compare(left: Text, right: Text): Comparison =
      Comparison(hieroglyph.CollationTable.root.compare(left, right))

    def key(text: Text): Array[Int]^{} = hieroglyph.CollationTable.root.key(text)

  // Raw codepoint order: deterministic and table-free, for machine-facing sorting such as
  // stable file listings. Not `String` order, which compares UTF-16 code units and so places
  // supplementary characters before U+E000..U+FFFF.
  given codepointCollation: Collation:
    def compare(left: Text, right: Text): Comparison =
      val leftString = left.s
      val rightString = right.s
      var leftIndex = 0
      var rightIndex = 0
      var result = 0

      while result == 0 && leftIndex < leftString.length && rightIndex < rightString.length do
        val leftCodepoint = java.lang.Character.codePointAt(leftString, leftIndex)
        val rightCodepoint = java.lang.Character.codePointAt(rightString, rightIndex)

        if leftCodepoint != rightCodepoint
        then result = if leftCodepoint < rightCodepoint then -1 else 1

        leftIndex += java.lang.Character.charCount(leftCodepoint)
        rightIndex += java.lang.Character.charCount(rightCodepoint)

      if result != 0 then Comparison(result)
      else if leftIndex < leftString.length then Comparison.More
      else if rightIndex < rightString.length then Comparison.Less
      else Comparison.Same

    def key(text: Text): Array[Int]^{} =
      val string = text.s
      val buffer = Array.scratch[Int](string.length)
      var size = 0
      var index = 0

      while index < string.length do
        val codepoint = java.lang.Character.codePointAt(string, index)
        buffer(size) = codepoint
        size += 1
        index += java.lang.Character.charCount(codepoint)

      val result = Array.scratch[Int](size)
      java.lang.System.arraycopy(buffer, 0, result, 0, size)
      Array.unsafeFrozen(result)
