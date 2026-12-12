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

import scala.quoted.*

import ambience.*, environments.javaBaseEnvironment, systems.javaBaseSystem
import anticipation.*
import contingency.*, strategies.throwUnsafely
import fulminate.*
import hellenism.*, classloaders.threadContextClassloader
import hieroglyph.*, textMetrics.uniformMetric
import phalanx.*, simdBackends.adaptiveSimd
import prepositional.*
import probably.*
import proscenium.*
import quantitative.*
import sedentary.*
import symbolism.*
import temporaryDirectories.systemTemporaryDirectory
import vacuous.*

import denominative.size

// How fast Gossamer's text algorithms are, and how fast they could be.
//
// The edit-distance rows run the same pairs of texts five ways: through Gossamer's
// `levenshteinProximity`; through Apache Commons Text, as its own users call it; as the plain
// one-row dynamic program anyone would write; as the bit-parallel algorithm of Myers and Hyyrö,
// which computes sixty-four cells of the table with each `Long` operation; and as a Phalanx loop,
// which computes the two terms of each cell that do not depend on its left neighbor in lanes,
// and leaves the third to an ordinary pass. The last two are candidates, written here to be
// measured before either is made Gossamer's own.
//
// The other rows set a Gossamer method beside the `java.lang.String` idiom for the same work.
enum Algorithm:
  case Gossamer, CommonsText, Plain, Myers, Phalanx

enum Folding:
  case Gossamer, Plain, Myers

enum Span:
  case Chars8, Chars32, Chars64, Chars256, Chars2048

enum Pair:
  case Similar, Unrelated, Wide

enum Similarity:
  case Gossamer, CommonsText

enum Idiom:
  case Gossamer, Java

object Benchmarks extends Suite("text-bench", m"Gossamer benchmarks"):
  given decimalizer: Decimalizer     = Decimalizer(2)
  given device:      BenchmarkDevice = LocalhostDevice

  val soliloquy: String =
    "To be, or not to be, that is the question: Whether 'tis nobler in the mind to suffer the "+
    "slings and arrows of outrageous fortune, or to take arms against a sea of troubles, and by "+
    "opposing end them. To die, to sleep; no more; and by a sleep to say we end the heart-ache "+
    "and the thousand natural shocks that flesh is heir to. "

  val lament: String =
    "O, that this too too solid flesh would melt, thaw and resolve itself into a dew, or that "+
    "the Everlasting had not fixed his canon 'gainst self-slaughter. How weary, stale, flat and "+
    "unprofitable seem to me all the uses of this world. Fie on it, ah fie, 'tis an unweeded "+
    "garden that grows to seed. "

  val lengths: Array[Int]^{} = Array(8, 32, 64, 256, 2048)

  def excerpt(source: String, length: Int): String =
    source.repeat(2048/source.length + 1).nn.substring(0, length).nn

  // A copy with a different character at one place in every thirteen and, where it is long
  // enough for that to leave something, without its middle character.
  def garble(source: String): String =
    val builder = new java.lang.StringBuilder()
    var index = 0

    while index < source.length do
      if index%13 == 5 then builder.append('*')
      else if index != source.length/2 || source.length < 32 then builder.append(source.charAt(index))

      index += 1

    new String(builder)

  // Text which the JVM stores as sixteen-bit characters.
  def widen(source: String): String = source.replace('e', 'є').nn

  // Fifteen pairs: for each `Pair`, one of each `Span`.
  val lefts: Array[Text]^{} = Array.tabulate(15): index =>
    val text = excerpt(soliloquy, lengths(index%5))
    (if index/5 == 2 then widen(text) else text).tt

  val rights: Array[Text]^{} = Array.tabulate(15): index =>
    val length = lengths(index%5)

    index/5 match
      case 0 => garble(excerpt(soliloquy, length)).tt
      case 1 => excerpt(lament, length).tt
      case _ => widen(excerpt(lament, length)).tt

  def gossamerDistance(index: Int): Int =
    import caseSensitivity.caseSensitive, proximities.levenshteinProximity
    lefts(index).proximity(rights(index))

  def gossamerFolded(index: Int): Int =
    import caseSensitivity.caseInsensitive, proximities.levenshteinProximity
    lefts(index).proximity(rights(index))

  // The rival: Apache Commons Text, written as its own users would use it.
  val commonsText: org.apache.commons.text.similarity.LevenshteinDistance =
    org.apache.commons.text.similarity.LevenshteinDistance.getDefaultInstance().nn

  def commonsDistance(index: Int): Int =
    commonsText.apply(lefts(index).s, rights(index).s).nn.intValue

  def plainDistance(index: Int): Int = plain(lefts(index).s, rights(index).s, false)
  def plainFolded(index: Int): Int = plain(lefts(index).s, rights(index).s, true)
  def myersDistance(index: Int): Int = myers(lefts(index).s, rights(index).s, false)
  def myersFolded(index: Int): Int = myers(lefts(index).s, rights(index).s, true)
  def phalanxDistance(index: Int): Int = lanes(lefts(index).s, rights(index).s)

  // The dynamic program over one row: `diagonal` is the cell above and to the left.
  def plain(left: String, right: String, fold: Boolean): Int =
    val n = right.length
    val row: Array[Int]^ = Array.allocate[Int](n + 1)
    var j = 0

    while j <= n do
      row(j) = j
      j += 1

    var i = 0

    while i < left.length do
      val char = if fold then Character.toUpperCase(left.charAt(i)) else left.charAt(i)
      var diagonal = row(0)
      row(0) = i + 1
      j = 1

      while j <= n do
        val other = if fold then Character.toUpperCase(right.charAt(j - 1)) else right.charAt(j - 1)
        val above = row(j)
        val substitution = if char == other then diagonal else diagonal + 1
        row(j) = math.min(substitution, math.min(above, row(j - 1)) + 1)
        diagonal = above
        j += 1

      i += 1

    row(n)

  // Where each character is in a pattern: a word, or several, whose bit `i` is set if the
  // character is the pattern's `i`th. Characters below 256 index a table; any others are found
  // by hashing, and a key of nought is an empty place, since nought is below 256.
  class Places
    ( narrow: Array[Long]^{}, keys: Array[Char]^{}, wide: Array[Long]^{}, words: Int, fold: Boolean ):

    def apply(char0: Char, word: Int): Long =
      val char = if fold then Character.toUpperCase(char0) else char0

      if char < 256 then narrow(char*words + word) else if keys.length == 0 then 0L else
        val mask = keys.length - 1
        var slot = ((char*0x9e3779b1) >>> 7) & mask
        while keys(slot) != 0 && keys(slot) != char do slot = (slot + 1) & mask
        wide(slot*words + word)

  def places(pattern: String, words: Int, fold: Boolean): Places =
    val narrow: Array[Long]^ = Array.allocate[Long](256*words)
    var beyond = false
    var index = 0

    while index < pattern.length do
      val char = if fold then Character.toUpperCase(pattern.charAt(index)) else pattern.charAt(index)

      if char < 256 then
        val cell = char*words + (index >>> 6)
        narrow(cell) = narrow(cell) | (1L << (index & 63))
      else beyond = true

      index += 1

    val slots = if beyond then math.max(16, Integer.highestOneBit(pattern.length*2 - 1)*2) else 0
    val keys: Array[Char]^ = Array.allocate[Char](slots)
    val wide: Array[Long]^ = Array.allocate[Long](slots*words)
    index = 0

    while beyond && index < pattern.length do
      val char = if fold then Character.toUpperCase(pattern.charAt(index)) else pattern.charAt(index)

      if char >= 256 then
        var slot = ((char*0x9e3779b1) >>> 7) & (slots - 1)
        while keys(slot) != 0 && keys(slot) != char do slot = (slot + 1) & (slots - 1)
        keys(slot) = char
        val cell = slot*words + (index >>> 6)
        wide(cell) = wide(cell) | (1L << (index & 63))

      index += 1

    Places(Array.freeze(narrow), Array.freeze(keys), Array.freeze(wide), words, fold)

  // Myers's bit-parallel algorithm, as Hyyrö gives it for the distance between whole texts. A
  // column of the table is kept as two words, of the places where it rises by one and where it
  // falls by one; a column is made from the last with a dozen word operations.
  def myers(left: String, right: String, fold: Boolean): Int =
    val pattern = if left.length <= right.length then left else right
    val text = if left.length <= right.length then right else left
    val m = pattern.length

    if m == 0 then text.length
    else if m <= 64 then myersWord(places(pattern, 1, fold), m, text)
    else myersWords(places(pattern, (m + 63) >>> 6, fold), m, text)

  def myersWord(places: Places, m: Int, text: String): Int =
    val last = 1L << (m - 1)
    var rises = -1L
    var falls = 0L
    var score = m
    var index = 0

    while index < text.length do
      val same = places(text.charAt(index), 0)
      val diagonal = (((same & rises) + rises) ^ rises) | same | falls
      var up = falls | ~(diagonal | rises)
      var down = diagonal & rises
      if (up & last) != 0L then score += 1
      if (down & last) != 0L then score -= 1
      up = (up << 1) | 1L
      down = down << 1
      rises = down | ~(diagonal | up)
      falls = up & diagonal
      index += 1

    score

  def myersWords(places: Places, m: Int, text: String): Int =
    val words = (m + 63) >>> 6
    val last = 1L << ((m - 1) & 63)
    val rises: Array[Long]^ = Array.allocate[Long](words)
    val falls: Array[Long]^ = Array.allocate[Long](words)
    var word = 0

    while word < words do
      rises(word) = -1L
      word += 1

    var score = m
    var index = 0

    while index < text.length do
      val char = text.charAt(index)
      var upCarry = 1L
      var downCarry = 0L
      word = 0

      while word < words do
        val rise = rises(word)
        val fall = falls(word)
        val same = places(char, word) | downCarry
        val diagonal = (((same & rise) + rise) ^ rise) | same | fall
        var up = fall | ~(diagonal | rise)
        var down = diagonal & rise

        if word == words - 1 then
          if (up & last) != 0L then score += 1
          if (down & last) != 0L then score -= 1

        val upNext = up >>> 63
        val downNext = down >>> 63
        up = (up << 1) | upCarry
        down = (down << 1) | downCarry
        upCarry = upNext
        downCarry = downNext
        rises(word) = down | ~(diagonal | up)
        falls(word) = up & diagonal
        word += 1

      index += 1

    score

  // A row of the table from the row above. The lanes hold the lesser of the two terms which
  // come from the row above; the term from the cell to the left needs the cell just made, so
  // an ordinary pass follows.
  def row(above: Array[Int]^, chars: Array[Int]^{}, char: Int, below: Array[Int]^, first: Int): Unit =
    above.simd: cell =>
      chars.simd: other =>
        below.simd: next =>
          val diagonal = cell.earlier(1)
          next() = (if other == char then diagonal else diagonal + 1).min(cell + 1)

    below(0) = first
    var j = 1

    while j < below.length do
      val left = below(j - 1) + 1
      if left < below(j) then below(j) = left
      j += 1

  def lanes(left: String, right: String): Int =
    val n = right.length
    val chars: Array[Int]^{} = Array.tabulate(n + 1)(j => if j == 0 then -1 else right.charAt(j - 1).toInt)
    val even: Array[Int]^ = Array.allocate[Int](n + 1)
    val odd: Array[Int]^ = Array.allocate[Int](n + 1)
    var j = 0

    while j <= n do
      even(j) = j
      j += 1

    var i = 0

    while i < left.length do
      if (i & 1) == 0 then row(even, chars, left.charAt(i).toInt, odd, i + 1)
      else row(odd, chars, left.charAt(i).toInt, even, i + 1)

      i += 1

    if (left.length & 1) == 0 then even(n) else odd(n)

  def gossamerJaroWinkler(index: Int): Double =
    import caseSensitivity.caseSensitive, proximities.jaroWinklerProximity
    lefts(index).proximity(rights(index))

  val commonsJaroWinkler: org.apache.commons.text.similarity.JaroWinklerSimilarity =
    new org.apache.commons.text.similarity.JaroWinklerSimilarity()

  def commonsJaroWinkler(index: Int): Double =
    commonsJaroWinkler.apply(lefts(index).s, rights(index).s).nn.doubleValue

  // The words of both speeches, without their punctuation, each once.
  val vocabulary: List[Text] =
    (soliloquy+lament).replaceAll("[^A-Za-z']+", " ").nn.strip().nn.toLowerCase.nn.tt.cut(t" ")

  val lexicon: Lexicon[Text] =
    import caseSensitivity.caseSensitive, proximities.levenshteinProximity
    Lexicon(vocabulary)

  def lexiconSearch(): Int = lexicon.search(t"fortunes", 2).size

  val speech: Text = excerpt(soliloquy, 2048).tt
  val speechWords: List[Text] = speech.cut(t" ")

  val javaWords: java.util.List[String] =
    val words = new java.util.ArrayList[String]()
    val tokens = new java.util.StringTokenizer(speech.s, " ")
    while tokens.hasMoreTokens do words.add(tokens.nextToken().nn)
    words

  val margin: Text = (" ".repeat(24).nn+soliloquy+" ".repeat(24).nn).tt

  def gossamerLower(): Text = speech.lower
  def javaLower(): String = speech.s.toLowerCase(java.util.Locale.ROOT).nn
  def gossamerSub(): Text = speech.sub(t"to", t"unto")
  def javaSub(): String = speech.s.replace("to", "unto").nn
  def gossamerTr(): Text = speech.tr('e', 'a')
  def javaTr(): String = speech.s.replace('e', 'a').nn
  def gossamerErase(): Text = speech.erase(',', ';')
  def javaErase(): String = speech.s.replace(",", "").nn.replace(";", "").nn
  def gossamerCut(): List[Text] = speech.cut(t" ")
  def javaCut(): Int = speech.s.split(" ").nn.length
  def gossamerJoin(): Text = speechWords.join(t" ")
  def javaJoin(): String = String.join(" ", javaWords).nn
  def gossamerTrim(): Text = margin.trim
  def javaTrim(): String = margin.s.strip().nn
  def gossamerPad(): Text = t"Elsinore".pad(80)
  def javaPad(): String = "Elsinore"+" ".repeat(72)
  def gossamerContains(): Boolean = speech.contains('?')
  def javaContains(): Boolean = speech.s.indexOf('?') >= 0

  def gossamerFlow(): Text =
    txt"""To be, or not to be, that is the question:
          Whether 'tis nobler in the mind to suffer
          The slings and arrows of outrageous fortune,

          Or to take arms against a sea of troubles,
          And by opposing end them."""

  def run(): Unit =
    var index = 0

    while index < 15 do
      val expected = commonsDistance(index)
      assert(gossamerDistance(index) == expected, "Gossamer disagrees on pair "+index)
      assert(plainDistance(index) == expected, "the plain loop disagrees on pair "+index)
      assert(myersDistance(index) == expected, "Myers disagrees on pair "+index)
      assert(phalanxDistance(index) == expected, "Phalanx disagrees on pair "+index)
      assert(plainFolded(index) == gossamerFolded(index), "the folded plain loop disagrees on pair "+index)
      assert(myersFolded(index) == gossamerFolded(index), "folded Myers disagrees on pair "+index)
      index += 1

    assert(gossamerLower().s == javaLower(), "lower disagrees")
    assert(gossamerSub().s == javaSub(), "sub disagrees")
    assert(gossamerTr().s == javaTr(), "tr disagrees")
    assert(gossamerErase().s == javaErase(), "erase disagrees")
    assert(gossamerCut().join(t" ") == speech, "cut disagrees")
    assert(gossamerJoin().s == javaJoin(), "join disagrees")
    assert(gossamerTrim().s == javaTrim(), "trim disagrees")
    assert(gossamerPad().s == javaPad(), "pad disagrees")
    assert(gossamerContains() == javaContains(), "contains disagrees")

    java.lang.System.out.nn.println:
      if Engine.vectorized then "Gossamer: the Phalanx rows measure vector kernels."
      else "Gossamer: no Vector API was found; the Phalanx rows measure sequential kernels."

    val bench = Bench()

    suite(m"Edit distance"):
      def distances(pair: Pair, name: Message): Unit =
        bench(name)
          ( target = 1*Second,
            baseline = Algorithm.Gossamer,
            comparison = Baseline(compare = Min) )

        . over(Algorithm, Span):
            case (algorithm, span) =>
              val index = pair.ordinal*5 + span.ordinal

              algorithm match
                case Algorithm.Gossamer =>
                  '{ gossamer.Benchmarks.gossamerDistance(${Expr(index)}) }

                case Algorithm.CommonsText =>
                  '{ gossamer.Benchmarks.commonsDistance(${Expr(index)}) }

                case Algorithm.Plain =>
                  '{ gossamer.Benchmarks.plainDistance(${Expr(index)}) }

                case Algorithm.Myers =>
                  '{ gossamer.Benchmarks.myersDistance(${Expr(index)}) }

                case Algorithm.Phalanx =>
                  '{ gossamer.Benchmarks.phalanxDistance(${Expr(index)}) }

      distances(Pair.Similar, m"Levenshtein distance of similar texts")
      distances(Pair.Unrelated, m"Levenshtein distance of unrelated texts")
      distances(Pair.Wide, m"Levenshtein distance of unrelated 16-bit texts")

      bench(m"Levenshtein distance, ignoring case")
        ( target = 1*Second,
          baseline = Folding.Gossamer,
          comparison = Baseline(compare = Min) )

      . over(Folding, Span):
          case (folding, span) =>
            val index = 5 + span.ordinal

            folding match
              case Folding.Gossamer => '{ gossamer.Benchmarks.gossamerFolded(${Expr(index)}) }
              case Folding.Plain    => '{ gossamer.Benchmarks.plainFolded(${Expr(index)}) }
              case Folding.Myers    => '{ gossamer.Benchmarks.myersFolded(${Expr(index)}) }

      bench(m"Jaro-Winkler similarity")
        ( target = 1*Second,
          baseline = Similarity.CommonsText,
          comparison = Baseline(compare = Min) )

      . over(Similarity, Span):
          case (similarity, span) =>
            val index = span.ordinal

            similarity match
              case Similarity.Gossamer =>
                '{ gossamer.Benchmarks.gossamerJaroWinkler(${Expr(index)}) }

              case Similarity.CommonsText =>
                '{ gossamer.Benchmarks.commonsJaroWinkler(${Expr(index)}) }

      bench(m"Search a lexicon within two edits")(target = 1*Second):
        '{ gossamer.Benchmarks.lexiconSearch() }

    suite(m"Text operations"):
      bench(m"Lower-case 2048 characters")
        ( target = 1*Second, baseline = Idiom.Java, comparison = Baseline(compare = Min) )
      . over(Idiom):
          case Idiom.Gossamer => '{ gossamer.Benchmarks.gossamerLower() }
          case Idiom.Java     => '{ gossamer.Benchmarks.javaLower() }

      bench(m"Substitute a word in 2048 characters")
        ( target = 1*Second, baseline = Idiom.Java, comparison = Baseline(compare = Min) )
      . over(Idiom):
          case Idiom.Gossamer => '{ gossamer.Benchmarks.gossamerSub() }
          case Idiom.Java     => '{ gossamer.Benchmarks.javaSub() }

      bench(m"Replace a character in 2048 characters")
        ( target = 1*Second, baseline = Idiom.Java, comparison = Baseline(compare = Min) )
      . over(Idiom):
          case Idiom.Gossamer => '{ gossamer.Benchmarks.gossamerTr() }
          case Idiom.Java     => '{ gossamer.Benchmarks.javaTr() }

      bench(m"Erase two characters from 2048")
        ( target = 1*Second, baseline = Idiom.Java, comparison = Baseline(compare = Min) )
      . over(Idiom):
          case Idiom.Gossamer => '{ gossamer.Benchmarks.gossamerErase() }
          case Idiom.Java     => '{ gossamer.Benchmarks.javaErase() }

      bench(m"Cut 2048 characters into words")
        ( target = 1*Second, baseline = Idiom.Java, comparison = Baseline(compare = Min) )
      . over(Idiom):
          case Idiom.Gossamer => '{ gossamer.Benchmarks.gossamerCut() }
          case Idiom.Java     => '{ gossamer.Benchmarks.javaCut() }

      bench(m"Join the words of 2048 characters")
        ( target = 1*Second, baseline = Idiom.Java, comparison = Baseline(compare = Min) )
      . over(Idiom):
          case Idiom.Gossamer => '{ gossamer.Benchmarks.gossamerJoin() }
          case Idiom.Java     => '{ gossamer.Benchmarks.javaJoin() }

      bench(m"Trim a speech with wide margins")
        ( target = 1*Second, baseline = Idiom.Java, comparison = Baseline(compare = Min) )
      . over(Idiom):
          case Idiom.Gossamer => '{ gossamer.Benchmarks.gossamerTrim() }
          case Idiom.Java     => '{ gossamer.Benchmarks.javaTrim() }

      bench(m"Pad a word to 80 characters")
        ( target = 1*Second, baseline = Idiom.Java, comparison = Baseline(compare = Min) )
      . over(Idiom):
          case Idiom.Gossamer => '{ gossamer.Benchmarks.gossamerPad() }
          case Idiom.Java     => '{ gossamer.Benchmarks.javaPad() }

      bench(m"Look for an absent character in 2048")
        ( target = 1*Second, baseline = Idiom.Java, comparison = Baseline(compare = Min) )
      . over(Idiom):
          case Idiom.Gossamer => '{ gossamer.Benchmarks.gossamerContains() }
          case Idiom.Java     => '{ gossamer.Benchmarks.javaContains() }

      bench(m"Flow a five-line txt literal")(target = 1*Second):
        '{ gossamer.Benchmarks.gossamerFlow() }
