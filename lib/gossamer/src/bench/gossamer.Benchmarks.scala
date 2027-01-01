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
import probably.Baseline.Compare.Min
import proscenium.*
import quantitative.*
import sedentary.*
import symbolism.*
import temporaryDirectories.systemTemporaryDirectory
import vacuous.*
import zephyrine.Region

import denominative.size

// How fast Gossamer's text algorithms are, and how fast they could be.
//
// The edit-distance rows run the same pairs of texts four ways: through Gossamer's
// `levenshteinProximity`, which is the bit-parallel algorithm of Myers and Hyyrö, sixty-four
// cells of the table to each `Long` operation; through Apache Commons Text, as its own users
// call it; as the plain one-row dynamic program anyone would write; and as a Phalanx loop, which
// computes the two terms of each cell that do not depend on its left neighbor in lanes, and
// leaves the third to an ordinary pass. The Phalanx loop is a candidate which lost: it is up
// to twice as fast as the plain loop, and a twentieth as fast as the words. It stays here so
// that the comparison can be made again when Phalanx changes.
//
// The other rows set a Gossamer method beside the `java.lang.String` idiom for the same work.
enum Algorithm:
  case Gossamer, CommonsText, Plain, Phalanx

enum Folding:
  case Gossamer, Plain

enum Span:
  case Chars8, Chars32, Chars64, Chars256, Chars2048

enum Pair:
  case Similar, Unrelated, Wide

enum Similarity:
  case Gossamer, CommonsText

enum Idiom:
  case Gossamer, Java

enum Search:
  case Gossamer, Java, Phalanx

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
    Primitive.substring(Primitive.repeat(source, 2048/source.length + 1), 0, length)

  // A copy with a different character at one place in every thirteen and, where it is long
  // enough for that to leave something, without its middle character.
  def garble(source: String): String =
    val builder = new java.lang.StringBuilder()
    var index = 0

    while index < source.length do
      if index%13 == 5 then builder.append('*')
      else if index != source.length/2 || source.length < 32 then builder.append(Primitive.charAt(source, index))

      index += 1

    new String(builder)

  // Text which the JVM stores as sixteen-bit characters.
  def widen(source: String): String = Primitive.replace(source, 'e', 'є')

  // Fifteen pairs: for each `Pair`, one of each `Span`.
  val lefts: Array[Text]^{} = Array.tabulate(15): index =>
    val text = excerpt(soliloquy, lengths(index%5))
    (if index/5 == 2 then widen(text) else text)

  val rights: Array[Text]^{} = Array.tabulate(15): index =>
    val length = lengths(index%5)

    index/5 match
      case 0 => garble(excerpt(soliloquy, length))
      case 1 => excerpt(lament, length)
      case _ => widen(excerpt(lament, length))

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
    commonsText.apply(lefts(index), rights(index)).nn.intValue

  def plainDistance(index: Int): Int = plain(lefts(index), rights(index), false)
  def plainFolded(index: Int): Int = plain(lefts(index), rights(index), true)
  def phalanxDistance(index: Int): Int = lanes(lefts(index), rights(index))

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
      val char =
        if fold then Character.toUpperCase(Primitive.charAt(left, i)) else Primitive.charAt(left, i)

      var diagonal = row(0)
      row(0) = i + 1
      j = 1

      while j <= n do
        val other =
          if fold
          then Character.toUpperCase(Primitive.charAt(right, j - 1))
          else Primitive.charAt(right, j - 1)

        val above = row(j)
        val substitution = if char == other then diagonal else diagonal + 1
        row(j) = math.min(substitution, math.min(above, row(j - 1)) + 1)
        diagonal = above
        j += 1

      i += 1

    row(n)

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
    val chars: Array[Int]^{} = Array.tabulate(n + 1)(j => if j == 0 then -1 else Primitive.charAt(right, j - 1).toInt)
    val even: Array[Int]^ = Array.allocate[Int](n + 1)
    val odd: Array[Int]^ = Array.allocate[Int](n + 1)
    var j = 0

    while j <= n do
      even(j) = j
      j += 1

    var i = 0

    while i < left.length do
      if (i & 1) == 0 then row(even, chars, Primitive.charAt(left, i).toInt, odd, i + 1)
      else row(odd, chars, Primitive.charAt(left, i).toInt, even, i + 1)

      i += 1

    if (left.length & 1) == 0 then even(n) else odd(n)

  def gossamerJaroWinkler(index: Int): Double =
    import caseSensitivity.caseSensitive, proximities.jaroWinklerProximity
    lefts(index).proximity(rights(index))

  val commonsJaroWinkler: org.apache.commons.text.similarity.JaroWinklerSimilarity =
    new org.apache.commons.text.similarity.JaroWinklerSimilarity()

  def commonsJaroWinkler(index: Int): Double =
    commonsJaroWinkler.apply(lefts(index), rights(index)).nn.doubleValue

  // The words of both speeches, without their punctuation, each once.
  val vocabulary: List[Text] =
    Primitive.replaceAll(soliloquy+lament, "[^A-Za-z']+", " ").trim.lower.cut(" ")

  val lexicon: Lexicon[Text] =
    import caseSensitivity.caseSensitive, proximities.levenshteinProximity
    Lexicon(vocabulary)

  def lexiconSearch(): Int = lexicon.search("fortunes", 2).size

  val speech: Text = excerpt(soliloquy, 2048)
  val speechWords: List[Text] = speech.cut(" ")

  val javaWords: java.util.List[String] =
    val words = new java.util.ArrayList[String]()
    val tokens = new java.util.StringTokenizer(speech, " ")
    while tokens.hasMoreTokens do words.add(tokens.nextToken().nn)
    words

  // The speech as ASCII, and the same text as the `String` a JVM user would hold it in. The
  // text sought is the speech's last sixteen characters, so a search reads all of it.
  val asciiSpeech: Ascii = Textual[Ascii](speech)
  val asciiWords: List[Ascii] = asciiSpeech.cut(" ")
  val asciiSpace: Ascii = Textual[Ascii](" ")
  val lastWord: Text = Primitive.substring(speech, speech.length - 16)
  val lastWordBytes: Data = Textual[Ascii](lastWord).bytes
  val lastWordAt: Int = Primitive.indexOf(speech, lastWord)

  def gossamerAsciiFind(): Int = asciiSpeech.offsetOf(lastWord).lay(-1)(_.n0)
  def javaAsciiFind(): Int = Primitive.indexOf(speech, lastWord)

  // The candidate: lanes look for the needle's first byte, and each place they find is checked
  // against the rest of it.
  def phalanxAsciiFind(): Int =
    val bytes: Data = asciiSpeech.bytes
    val needle: Data = lastWordBytes
    val first: Byte = needle.readUnchecked(0)
    val last = bytes.length - needle.length
    var position = 0
    var found = -1

    while found < 0 && position <= last do
      val start = position

      val next: Optional[denominative.Ordinal] =
        Region.over[Data, Optional[denominative.Ordinal]](Array.unsafeJvm(bytes), start, last + 1): window =>
          extent => window.simd(extent)(byte => (byte == first).first)

      val candidate = next.lay(-1)(start + _.n0)

      if candidate < 0 then position = last + 1 else
        var index = 1

        while index < needle.length
          && bytes.readUnchecked(candidate + index) == needle.readUnchecked(index)
        do index += 1

        if index == needle.length then found = candidate else position = candidate + 1

    found

  def gossamerAsciiTally(): Int = asciiSpeech.tally("the")

  def javaAsciiTally(): Int =
    var count = 0
    var index = Primitive.indexOf(speech, "the")

    while index >= 0 do
      count += 1
      index = Primitive.indexOf(speech, "the", index + 3)

    count

  def gossamerAsciiCut(): List[Ascii] = asciiSpeech.cut(" ")
  def gossamerAsciiJoin(): Ascii = asciiWords.join(asciiSpace)

  val margin: Text = Primitive.repeat(" ", 24)+soliloquy+Primitive.repeat(" ", 24)

  def gossamerLower(): Text = speech.lower
  def javaLower(): String = Primitive.toLowerCase(speech, java.util.Locale.ROOT.nn)
  def gossamerSub(): Text = speech.sub("to", "unto")
  def javaSub(): String = Primitive.replace(speech, "to", "unto")
  def gossamerTr(): Text = speech.tr('e', 'a')
  def javaTr(): String = Primitive.replace(speech, 'e', 'a')
  def gossamerErase(): Text = speech.erase(',', ';')
  def javaErase(): String = Primitive.replace(Primitive.replace(speech, ",", ""), ";", "")
  def gossamerCut(): List[Text] = speech.cut(" ")
  def javaCut(): Int = Primitive.split(speech, " ").length
  def gossamerJoin(): Text = speechWords.join(" ")
  def javaJoin(): String = String.join(" ", javaWords).nn
  def gossamerTrim(): Text = margin.trim
  def javaTrim(): String = Primitive.strip(margin)
  def gossamerPad(): Text = "Elsinore".pad(80)
  def javaPad(): String = "Elsinore"+Primitive.repeat(" ", 72)
  def gossamerContains(): Boolean = speech.contains('?')
  def javaContains(): Boolean = Primitive.indexOf(speech, '?') >= 0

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
      assert(phalanxDistance(index) == expected, "Phalanx disagrees on pair "+index)
      assert(plainFolded(index) == gossamerFolded(index), "the folded plain loop disagrees on pair "+index)
      index += 1

    assert(gossamerLower() == javaLower(), "lower disagrees")
    assert(gossamerSub() == javaSub(), "sub disagrees")
    assert(gossamerTr() == javaTr(), "tr disagrees")
    assert(gossamerErase() == javaErase(), "erase disagrees")
    assert(gossamerCut().join(" ") == speech, "cut disagrees")
    assert(gossamerJoin() == javaJoin(), "join disagrees")
    assert(gossamerTrim() == javaTrim(), "trim disagrees")
    assert(gossamerPad() == javaPad(), "pad disagrees")
    assert(gossamerContains() == javaContains(), "contains disagrees")
    assert(gossamerAsciiFind() == lastWordAt, "the Ascii search disagrees: "+gossamerAsciiFind())
    assert(javaAsciiFind() == lastWordAt, "the String search disagrees")
    assert(phalanxAsciiFind() == lastWordAt, "the Phalanx search disagrees: "+phalanxAsciiFind())
    assert(gossamerAsciiTally() == javaAsciiTally(), "the Ascii tally disagrees")
    assert(gossamerAsciiCut().join(asciiSpace).plain == speech, "the Ascii cut disagrees")
    assert(gossamerAsciiJoin().plain == javaJoin(), "the Ascii join disagrees")

    java.lang.System.out.nn.println:
      if Engine.vectorized then "Gossamer: the Phalanx rows measure vector kernels."
      else "Gossamer: no Vector API was found; the Phalanx rows measure sequential kernels."

    val bench = Bench()

    suite(m"Edit distance"):
      def distances(pair: Pair, name: Message): Unit =
        bench(name)
          ( target = 1*Second,
            baseline = Algorithm.Plain,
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

                case Algorithm.Phalanx =>
                  '{ gossamer.Benchmarks.phalanxDistance(${Expr(index)}) }

      distances(Pair.Similar, m"Levenshtein distance of similar texts")
      distances(Pair.Unrelated, m"Levenshtein distance of unrelated texts")
      distances(Pair.Wide, m"Levenshtein distance of unrelated 16-bit texts")

      bench(m"Levenshtein distance, ignoring case")
        ( target = 1*Second,
          baseline = Folding.Plain,
          comparison = Baseline(compare = Min) )

      . over(Folding, Span):
          case (folding, span) =>
            val index = 5 + span.ordinal

            folding match
              case Folding.Gossamer => '{ gossamer.Benchmarks.gossamerFolded(${Expr(index)}) }
              case Folding.Plain    => '{ gossamer.Benchmarks.plainFolded(${Expr(index)}) }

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

      bench(m"Find the end of 2048 ASCII bytes")
        ( target = 1*Second, baseline = Search.Java, comparison = Baseline(compare = Min) )
      . over(Search):
          case Search.Gossamer => '{ gossamer.Benchmarks.gossamerAsciiFind() }
          case Search.Java     => '{ gossamer.Benchmarks.javaAsciiFind() }
          case Search.Phalanx  => '{ gossamer.Benchmarks.phalanxAsciiFind() }

      bench(m"Count a word in 2048 ASCII bytes")
        ( target = 1*Second, baseline = Idiom.Java, comparison = Baseline(compare = Min) )
      . over(Idiom):
          case Idiom.Gossamer => '{ gossamer.Benchmarks.gossamerAsciiTally() }
          case Idiom.Java     => '{ gossamer.Benchmarks.javaAsciiTally() }

      bench(m"Cut 2048 ASCII bytes into words")
        ( target = 1*Second, baseline = Idiom.Java, comparison = Baseline(compare = Min) )
      . over(Idiom):
          case Idiom.Gossamer => '{ gossamer.Benchmarks.gossamerAsciiCut() }
          case Idiom.Java     => '{ gossamer.Benchmarks.javaCut() }

      bench(m"Join the words of 2048 ASCII bytes")
        ( target = 1*Second, baseline = Idiom.Java, comparison = Baseline(compare = Min) )
      . over(Idiom):
          case Idiom.Gossamer => '{ gossamer.Benchmarks.gossamerAsciiJoin() }
          case Idiom.Java     => '{ gossamer.Benchmarks.javaJoin() }

      bench(m"Flow a five-line txt literal")(target = 1*Second):
        '{ gossamer.Benchmarks.gossamerFlow() }

    suite(m"Choosing among texts, 1024 times"):
      bench(m"Choose among CSS's 27 value primitives, each as often as any other")
        ( target = 1*Second, baseline = Dispatch.Matched, comparison = Baseline(compare = Min) )
      . over(Dispatch):
          case Dispatch.Switched => '{ gossamer.SwitchData.cssEvenSwitched() }
          case Dispatch.Matched  => '{ gossamer.SwitchData.cssEvenMatched() }

      bench(m"Choose among SVG's 8 figures, each as often as any other")
        ( target = 1*Second, baseline = Dispatch.Matched, comparison = Baseline(compare = Min) )
      . over(Dispatch):
          case Dispatch.Switched => '{ gossamer.SwitchData.svgEvenSwitched() }
          case Dispatch.Matched  => '{ gossamer.SwitchData.svgEvenMatched() }

      bench(m"Choose among SVG's 8 figures, as often as drawings have them")
        ( target = 1*Second, baseline = Dispatch.Matched, comparison = Baseline(compare = Min) )
      . over(Dispatch):
          case Dispatch.Switched => '{ gossamer.SwitchData.svgUsualSwitched() }
          case Dispatch.Matched  => '{ gossamer.SwitchData.svgUsualMatched() }

      bench(m"Choose among HTTP's methods, as often as requests have them")
        ( target = 1*Second, baseline = Dispatch.Matched, comparison = Baseline(compare = Min) )
      . over(Dispatch):
          case Dispatch.Switched => '{ gossamer.SwitchData.httpUsualSwitched() }
          case Dispatch.Matched  => '{ gossamer.SwitchData.httpUsualMatched() }

      bench(m"Choose among 14 aliases of the standard fonts")
        ( target = 1*Second, baseline = Dispatch.Matched, comparison = Baseline(compare = Min) )
      . over(Dispatch):
          case Dispatch.Switched => '{ gossamer.SwitchData.fontEvenSwitched() }
          case Dispatch.Matched  => '{ gossamer.SwitchData.fontEvenMatched() }

    suite(m"Choosing among a few texts, 1024 times"):
      bench(m"Choose among two plays' names")
        ( target = 1*Second, baseline = Dispatch.Matched, comparison = Baseline(compare = Min) )
      . over(Dispatch):
          case Dispatch.Switched => '{ gossamer.SwitchFew.twoHashed() }
          case Dispatch.Matched  => '{ gossamer.SwitchFew.twoMatched() }

      bench(m"Choose among three plays' names")
        ( target = 1*Second, baseline = Dispatch.Matched, comparison = Baseline(compare = Min) )
      . over(Dispatch):
          case Dispatch.Switched => '{ gossamer.SwitchFew.threeHashed() }
          case Dispatch.Matched  => '{ gossamer.SwitchFew.threeMatched() }

      bench(m"Choose among four plays' names")
        ( target = 1*Second, baseline = Dispatch.Matched, comparison = Baseline(compare = Min) )
      . over(Dispatch):
          case Dispatch.Switched => '{ gossamer.SwitchFew.fourHashed() }
          case Dispatch.Matched  => '{ gossamer.SwitchFew.fourMatched() }

      bench(m"Choose among six plays' names")
        ( target = 1*Second, baseline = Dispatch.Matched, comparison = Baseline(compare = Min) )
      . over(Dispatch):
          case Dispatch.Switched => '{ gossamer.SwitchFew.sixHashed() }
          case Dispatch.Matched  => '{ gossamer.SwitchFew.sixMatched() }

      bench(m"Choose among two plays' names, for a name which is half the time none")
        ( target = 1*Second, baseline = Dispatch.Matched, comparison = Baseline(compare = Min) )
      . over(Dispatch):
          case Dispatch.Switched => '{ gossamer.SwitchFew.twoStrangeHashed() }
          case Dispatch.Matched  => '{ gossamer.SwitchFew.twoStrangeMatched() }

      bench(m"Choose among three plays' names, for a name which is half the time none")
        ( target = 1*Second, baseline = Dispatch.Matched, comparison = Baseline(compare = Min) )
      . over(Dispatch):
          case Dispatch.Switched => '{ gossamer.SwitchFew.threeStrangeHashed() }
          case Dispatch.Matched  => '{ gossamer.SwitchFew.threeStrangeMatched() }

      bench(m"Choose among four plays' names, for a name which is half the time none")
        ( target = 1*Second, baseline = Dispatch.Matched, comparison = Baseline(compare = Min) )
      . over(Dispatch):
          case Dispatch.Switched => '{ gossamer.SwitchFew.fourStrangeHashed() }
          case Dispatch.Matched  => '{ gossamer.SwitchFew.fourStrangeMatched() }

      bench(m"Choose among six plays' names, for a name which is half the time none")
        ( target = 1*Second, baseline = Dispatch.Matched, comparison = Baseline(compare = Min) )
      . over(Dispatch):
          case Dispatch.Switched => '{ gossamer.SwitchFew.sixStrangeHashed() }
          case Dispatch.Matched  => '{ gossamer.SwitchFew.sixStrangeMatched() }
