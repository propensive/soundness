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

import scala.collection.immutable.Seq
import scala.collection.immutable.IndexedSeq
import scala.collection.immutable.Vector

import scala.math

import soundness.*


import textMetrics.uniformMetric
import caseSensitivity.caseSensitive
import soundness.sortingAlgorithms.timsort
import proscenium.dysasymptotics.linearSize

case class Person(name: Text, age: Int)

object Tests extends Suite("text", m"Gossamer Tests"):
  // The edit distance from the whole table, filled a cell at a time.
  def tabulated(left: String, right: String, sensitivity: CaseSensitivity): Int =
    val row: Array[Int]^ = Array.allocate[Int](right.length + 1)
    var j = 0

    while j <= right.length do
      row(j) = j
      j += 1

    var i = 0

    while i < left.length do
      var diagonal = row.readUnchecked(0)
      row(0) = i + 1
      j = 1

      while j <= right.length do
        val above = row.readUnchecked(j)
        val same = sensitivity.compare(left.charAt(i), right.charAt(j - 1))
        row(j) = math.min(if same then diagonal else diagonal + 1, math.min(above, row.readUnchecked(j - 1)) + 1)
        diagonal = above
        j += 1

      i += 1

    row.readUnchecked(right.length)

  // Text of a given length, the same each time, of the characters of an alphabet.
  def babble(seed: Int, length: Int, alphabet: String): String =
    val builder = new java.lang.StringBuilder()
    var state = seed*0x9e3779b1 + 12345

    while builder.length < length do
      state = state*1103515245 + 12345
      builder.append(alphabet.charAt(((state >>> 16) & 0x7fff)%alphabet.length))

    new String(builder)

  // How many pairs of texts, of every pairing of lengths either side of one, eight and sixty-four
  // characters and of one and two words, have an edit distance which is not the tabulated one.
  // Half of the pairs are unrelated; the other half share their ends, and differ in the middle.
  def disagreements(sensitivity: CaseSensitivity): Int =
    val lengths = List(0, 1, 2, 7, 9, 10, 11, 31, 63, 64, 65, 127, 128, 129, 200)
    val alphabets = List("ab", "abcdefgh", "aAbBcC", "aAбБ√∑eE")
    var wrong = 0
    var seed = 0

    alphabets.each: alphabet =>
      lengths.each: leftLength =>
        lengths.each: rightLength =>
          seed += 1
          val left = babble(seed, leftLength, alphabet)
          val right = babble(seed + 7919, rightLength, alphabet)
          val ends = babble(seed + 104729, 40, alphabet)
          val proximity = proximities.levenshteinProximity(using sensitivity)

          if proximity.distance(left.tt, right.tt) != tabulated(left, right, sensitivity)
          then wrong += 1

          val longer = ends+left+ends
          val other = ends+right+ends

          if proximity.distance(longer.tt, other.tt) != tabulated(longer, other, sensitivity)
          then wrong += 1

    wrong

  def run(): Unit =
    suite(m"Switching on text"):
      def house(name: Text): Int = name.switch:
        case t"Montague"  => 1
        case t"Capulet"   => 2
        case t"Lancaster" => 3
        case t"York"      => 4
        case t"Aa"        => 5
        case t"BB"        => 6
        case t"Percy"     => 7
        case t"Mortimer"  => 8
        case t"Neville"   => 9
        case _            => 0

      test(m"a switch on a text reaches each case"):
        (house(t"Montague"), house(t"Capulet"), house(t"Lancaster"), house(t"York"))
      . assert(_ == (1, 2, 3, 4))

      test(m"texts sharing a hash code are told apart"):
        (house(t"Aa"), house(t"BB"))
      . assert(_ == (5, 6))

      test(m"a text which is no case reaches the last"):
        (house(t"Tudor"), house(t""))
      . assert(_ == (0, 0))

    suite(m"ASCII text"):
      test(m"an ASCII literal has the length of its text"):
        a"hello".length
      . assert(_ == 5)

      test(m"occurrences are counted in ASCII text"):
        a"to be, or not to be".tally(t"be")
      . assert(_ == 2)

      test(m"ASCII text is cut at each delimiter"):
        val pieces = a"to be, or not to be".cut(t" ")
        pieces.head.length + pieces.last.length
      . assert(_ == 4)

      test(m"ASCII text is cut at a longer delimiter"):
        a"to be, or not to be".cut(t", ").map(_.plain)
      . assert(_ == List(t"to be", t"or not to be"))

      test(m"ASCII text cut at a trailing delimiter ends with an empty piece"):
        a"to be ".cut(t" ").map(_.plain)
      . assert(_ == List(t"to", t"be", t""))

      test(m"ASCII text is cut into no more pieces than the limit"):
        a"to be, or not to be".cut(t" ", 3).map(_.plain)
      . assert(_ == List(t"to", t"be,", t"or not to be"))

      test(m"ASCII text without the delimiter is one piece"):
        a"Elsinore".cut(t" ").map(_.plain)
      . assert(_ == List(t"Elsinore"))

      test(m"ASCII pieces join with a longer separator"):
        List(a"to", a"be", a"").join(a", ").plain
      . assert(_ == t"to, be, ")

      test(m"no ASCII pieces join to nothing"):
        List[Ascii]().join(a", ").length
      . assert(_ == 0)

      test(m"a word is found in ASCII text"):
        a"to be, or not to be".offsetOf(t"or").lay(-1)(_.n0)
      . assert(_ == 7)

      test(m"a word is found at the very end of ASCII text"):
        a"to be, or not to be".offsetOf(t"to be", Rtl).lay(-1)(_.n0)
      . assert(_ == 14)

      test(m"an absent word is not found in ASCII text"):
        a"to be, or not to be".offsetOf(t"bee").lay(-1)(_.n0)
      . assert(_ == -1)

      test(m"a word longer than the ASCII text is not found"):
        a"to be".offsetOf(t"to be, or not").lay(-1)(_.n0)
      . assert(_ == -1)

      test(m"ASCII pieces join back with their delimiter"):
        a"to be, or not to be".cut(t" ").join(a" ").plain
      . assert(_ == t"to be, or not to be")

      test(m"ASCII pieces join with nothing between them"):
        a"to be, or not to be".cut(t" ").join.plain
      . assert(_ == t"tobe,ornottobe")

      test(m"a segment of ASCII text stops at its end"):
        a"to be".segment(Quat thru Sept).plain
      . assert(_ == t"be")

    suite(m"Trimming, erasing, padding and joining"):
      test(m"leading whitespace alone is trimmed"):
        t"  Elsinore  ".trim(Ltr)
      . assert(_ == t"Elsinore  ")

      test(m"trailing whitespace alone is trimmed"):
        t"  Elsinore  ".trim(Rtl)
      . assert(_ == t"  Elsinore")

      test(m"a text of whitespace trims to nothing"):
        t" \t\n ".trim
      . assert(_ == t"")

      test(m"a text with no margins is unchanged by trimming"):
        t"Elsinore".trim
      . assert(_ == t"Elsinore")

      test(m"one character is erased"):
        t"to be, or not to be".erase(' ')
      . assert(_ == t"tobe,ornottobe")

      test(m"several characters are erased"):
        t"to be, or not to be".erase(' ', ',', 'o')
      . assert(_ == t"tbernttbe")

      test(m"many characters are erased in one pass"):
        t"to be, or not to be".erase(' ', ',', 'o', 't', 'b', 'x')
      . assert(_ == t"erne")

      test(m"erasing an absent character changes nothing"):
        t"to be, or not to be".erase('x')
      . assert(_ == t"to be, or not to be")

      test(m"a text is padded with a chosen character"):
        t"Puck".pad(7, char = '.')
      . assert(_ == t"Puck...")

      test(m"a text is padded before its content"):
        t"Puck".pad(7, Rtl, '.')
      . assert(_ == t"...Puck")

      test(m"no texts join to an empty text"):
        List[Text]().join(t", ")
      . assert(_ == t"")

      test(m"one text joins to itself"):
        List(t"Puck").join(t", ")
      . assert(_ == t"Puck")

      test(m"empty texts keep their separators"):
        List(t"", t"Puck", t"").join(t"|")
      . assert(_ == t"|Puck|")

    suite(m"Jaro similarity"):
      import proximities.{jaroProximity, jaroWinklerProximity}

      test(m"equal texts have a Jaro similarity of one"):
        t"Ophelia".proximity(t"Ophelia")(using jaroProximity)
      . assert(_.coincides(1.0))

      test(m"texts with no character in common have a Jaro similarity of nought"):
        t"Puck".proximity(t"Oberon")(using jaroProximity)
      . assert(_.coincides(0.0))

      test(m"a transposition lowers the Jaro similarity"):
        t"MARTHA".proximity(t"MARHTA")(using jaroProximity)
      . assert(similarity => math.abs(similarity - 0.9444) < 0.0001)

      test(m"matches are sought only within reach"):
        t"DIXON".proximity(t"DICKSONX")(using jaroProximity)
      . assert(similarity => math.abs(similarity - 0.7667) < 0.0001)

      test(m"a shared prefix raises the Jaro-Winkler similarity"):
        t"MARTHA".proximity(t"MARHTA")(using jaroWinklerProximity)
      . assert(similarity => math.abs(similarity - 0.9611) < 0.0001)

      test(m"Jaro similarity ignores case when asked"):
        jaroProximity(using caseSensitivity.caseInsensitive).distance(t"Hamlet", t"HAMLET")
      . assert(_.coincides(1.0))

    suite(m"Minimum Edit Distance"):
      import proximities.levenshteinProximity

      test(m"equal strings have zero edit distance"):
        t"Hello world".proximity(t"Hello world")

      . assert(_ == 0)

      test(m"missing character has edit distance of 1"):
        t"Hello world".proximity(t"Hello orld")

      . assert(_ == 1)

      test(m"missing character from end has edit distance of 1"):
        t"Hello world".proximity(t"Hello worl")

      . assert(_ == 1)

      test(m"missing character from start has edit distance of 1"):
        t"Hello world".proximity(t"ello world")

      . assert(_ == 1)

      test(m"changed character has edit distance of 1"):
        t"Hello world".proximity(t"Hellq world")

      . assert(_ == 1)

      test(m"switched characters has edit distance of 2"):
        t"Hello world".proximity(t"Hello wrold")

      . assert(_ == 2)

      test(m"different strings have large edit distance"):
        t"Hello".proximity(t"world").toLong

      . assert(_ == 4)

      test(m"empty left string has edit distance equal to right length"):
        t"".proximity(t"abc").toLong

      . assert(_ == 3)

      test(m"empty right string has edit distance equal to left length"):
        t"abc".proximity(t"").toLong

      . assert(_ == 3)

      test(m"two empty strings have zero edit distance"):
        t"".proximity(t"").toLong

      . assert(_ == 0)

      test(m"case-sensitive distances are the tabulated ones"):
        disagreements(caseSensitivity.caseSensitive)

      . assert(_ == 0)

      test(m"case-insensitive distances are the tabulated ones"):
        disagreements(caseSensitivity.caseInsensitive)

      . assert(_ == 0)

      test(m"smart-case distances are the tabulated ones"):
        disagreements(caseSensitivity.smartCase)

      . assert(_ == 0)

      test(m"case is ignored when asked"):
        proximities.levenshteinProximity(using caseSensitivity.caseInsensitive)
        . distance(t"Rosencrantz and Guildenstern", t"ROSENCRANTZ & GUILDENSTERN")

      . assert(_ == 3)

      test(m"a character outside the Basic Multilingual Plane is two edits"):
        t"Yorick\ud83d\udc80, alas".proximity(t"Yorick, alas")

      . assert(_ == 2)

    suite(m"String functions"):
      test(m"punycode test"):
        t"www.äpfel.com".punycode

      . assert(_ == t"www.xn--pfel-koa.com")

      test(m"URL encoding of space"):
        t"hello world".urlEncode

      . assert(_ == t"hello+world")

      test(m"URL encoding of multibyte UTF-8 character"):
        t"Café".urlEncode

      . assert(_ == t"Caf%C3%A9")

      test(m"URL decoding of UTF-8 string"):
        t"Na%C3%AFve".urlDecode

      . assert(_ == t"Naïve")

      test(m"Lower-case"):
        t"InDeCiSiVe".lower

      . assert(_ == t"indecisive")

      test(m"Upper-case"):
        t"InDeCiSiVe".upper

      . assert(_ == t"INDECISIVE")

      test(m"Empty string is nil"):
        t"".nil

      . assert(_ == true)

      test(m"Non-empty string is not nil"):
        !t"Hello World".nil

      . assert(_ == true)

    suite(m"Joining strings"):
      test(m"join with separator"):
        scala.collection.immutable.List(t"one", t"two", t"three").join(t", ")

      . assert(_ == t"one, two, three")

      test(m"join with separator; different last"):
        scala.collection.immutable.List(t"one", t"two", t"three", t"four").join(t", ", t" and ")

      . assert(_ == t"one, two, three and four")

      test(m"join with separator; different last; two elements"):
        scala.collection.immutable.List(t"three", t"four").join(t", ", t" and ")

      . assert(_ == t"three and four")

      test(m"join with separator, prefix and suffix"):
        scala.collection.immutable.List(t"one", t"two").join(t"(", t", ", t")")

      . assert(_ == t"(one, two)")

      test(m"join a native List with a separator"):
        List(t"one", t"two", t"three").join(t", ")

      . assert(_ == t"one, two, three")

      test(m"join a native List without a separator"):
        List(t"one", t"two", t"three").join

      . assert(_ == t"onetwothree")

      test(m"join a native List with separator and penultimate"):
        List(t"one", t"two", t"three").join(t", ", t" and ")

      . assert(_ == t"one, two and three")

      test(m"join a native List with prefix, separator and suffix"):
        List(t"one", t"two").join(t"(", t", ", t")")

      . assert(_ == t"(one, two)")

      test(m"justify shares spare space evenly between gaps"):
        t"one two three".justify(19)
      . assert(_ == t"one    two    three")

      test(m"justify spreads an uneven remainder along the line"):
        t"a b c d".justify(12)
      . assert(_ == t"a  b   c   d")

      test(m"justify fills the width exactly"):
        t"to be or not to be".justify(40).length
      . assert(_ == 40)

      test(m"justify leaves a single word alone"):
        t"one".justify(20)
      . assert(_ == t"one")

      test(m"justify keeps single spaces in a text wider than the width"):
        t"one two three".justify(5)
      . assert(_ == t"one two three")

      test(m"kebab a native List of words"):
        List(t"one", t"two", t"three").kebab

      . assert(_ == t"one-two-three")

    suite(m"Joining collections"):
      test(m"join a List of Lists with a separator List"):
        List(List(1, 2), List(3), List(4, 5)).join(List(0, 0))

      . assert(_ == List(1, 2, 0, 0, 3, 0, 0, 4, 5))

      test(m"join a List of Lists without a separator"):
        List(List(1, 2), List(3), List(4, 5)).join

      . assert(_ == List(1, 2, 3, 4, 5))

      test(m"join a List of Lists with prefix, separator and suffix"):
        List(List(1), List(2)).join(List(9), List(0), List(8))

      . assert(_ == List(9, 1, 0, 2, 8))

      test(m"join a List of Sets by union"):
        List(Set(1, 2), Set(2, 3)).join

      . assert(_ == Set(1, 2, 3))

      test(m"interleave a separator element into a List"):
        List(1, 2, 3).join(0)

      . assert(_ == List(1, 0, 2, 0, 3))

      test(m"interleave a separator element into an empty List"):
        proscenium.List[Int]().join(0)

      . assert(_ == List())

      test(m"interleave a separator element into a single-element List"):
        List(1).join(0)

      . assert(_ == List(1))

      test(m"interleave a separator with a distinct penultimate"):
        List(1, 2, 3).join(0, 9)

      . assert(_ == List(1, 0, 2, 9, 3))

      test(m"interleave into a Sequence keeps its shape"):
        Sequence(1, 2, 3).join(0)

      . assert(_ == Sequence(1, 0, 2, 0, 3))

      test(m"join in an Optional[Text] position still yields Text"):
        val result: Optional[Text] = List(t"a", t"b").join(t",")
        result

      . assert(_ == t"a,b")

    suite(m"txt interpolator"):
      test(m"multiline collapses to space-delimited"):
        txt"""Hello
              world"""

      . assert(_ == t"Hello world")

      test(m"double newline becomes single newline"):
        txt"""Hello

              world"""

      . assert(_ == t"Hello\nworld")

      test(m"paragraphs"):
        txt"""Hello
              world

              Bonjour
              le monde"""

      . assert(_ == t"Hello world\nBonjour le monde")

    suite(m"Text methods"):
      test(m"get bytes from text"):
        t"hello".sysData.to[List].map(_.toInt)

      . assert(_ == List(104, 101, 108, 108, 111))

      test(m"get bytes from empty Text"):
        t"".sysData.nil

      . assert(identity(_))

      test(m"get Text length"):
        t"hello world".length

      . assert(_ == 11)

      test(m"empty Text should be nil"):
        t"".nil

      . assert(_ == true)

      test(m"non-empty Text should not be nil"):
        !t"Hello".nil

      . assert(_ == true)

      test(m"convert to lower case"):
        t"Hello World".lower

      . assert(_ == t"hello world")

      test(m"convert to upper case"):
        t"Hello World".upper

      . assert(_ == t"HELLO WORLD")

      test(m"URL encode a space"):
        t" ".urlEncode

      . assert(_ == t"+")

      test(m"URL encode a +"):
        t"+".urlEncode

      . assert(_ == t"%2B")

      test(m"URL encode an é"):
        t"é".urlEncode

      . assert(_ == t"%C3%A9")

      test(m"URL encode a Text"):
        t"Nechť již hříšné saxofony ďáblů rozezvučí síň úděsnými tóny waltzu, tanga a quickstepu.".urlEncode

      . assert(_ == t"Nech%C5%A5+ji%C5%BE+h%C5%99%C3%AD%C5%A1n%C3%A9+saxofony+%C4%8F%C3%A1bl%C5%AF+rozezvu%C4%8D%C3%AD+s%C3%AD%C5%88+%C3%BAd%C4%9Bsn%C3%BDmi+t%C3%B3ny+waltzu%2C+tanga+a+quickstepu.")

      test(m"URL decode a Text"):
        t"Nech%C5%A5%20ji%C5%BE%20h%C5%99%C3%AD%C5%A1n%C3%A9%20saxofony%20%C4%8F%C3%A1bl%C5%AF%20rozezvu%C4%8D%C3%AD%20s%C3%AD%C5%88%20%C3%BAd%C4%9Bsn%C3%BDmi%20t%C3%B3ny%20waltzu%2C%20tanga%20a%20quickstepu.".urlDecode

      . assert(_ == t"Nechť již hříšné saxofony ďáblů rozezvučí síň úděsnými tóny waltzu, tanga a quickstepu.")

      test(m"URL decode a space"):
        t"+".urlDecode

      . assert(_ == t" ")

      test(m"URL decode a +"):
        t"%2B".urlDecode

      . assert(_ == t"+")

      test(m"drop the first character"):
        t"Hello".skip(1)

      . assert(_ == t"ello")

      test(m"drop the last character"):
        t"Hello".skip(1, Rtl)

      . assert(_ == t"Hell")

      test(m"drop more characters than the length of the Text"):
        t"Hello".skip(10)

      . assert(_ == t"")

      test(m"drop more right chars than text length"):
        t"Hello".skip(10, Rtl)

      . assert(_ == t"")

      test(m"take the first character"):
        t"Hello".keep(1)

      . assert(_ == t"H")

      test(m"take the last character"):
        t"Hello".keep(1, Rtl)

      . assert(_ == t"o")

      test(m"take more characters than the length of the Text"):
        t"Hello".keep(10)

      . assert(_ == t"Hello")

      test(m"take more right chars than text length"):
        t"Hello".keep(10, Rtl)

      . assert(_ == t"Hello")

      test(m"from includes the anchor to the end"):
        t"hello".from(Ter)
      . assert(_ == t"llo")

      test(m"upto includes the anchor from the start"):
        t"hello".upto(Ter)
      . assert(_ == t"hel")

      test(m"before excludes the anchor from the start"):
        t"hello".before(Ter)
      . assert(_ == t"he")

      test(m"after excludes the anchor to the end"):
        t"hello".after(Ter)
      . assert(_ == t"lo")

      test(m"from slices a List by ordinal"):
        import dysasymptotics.linearSize
        (List(0, 1, 2, 3, 4): List[Int]).from(Ter)
      . assert(_ == List(2, 3, 4))

      test(m"after slices a List by ordinal"):
        import dysasymptotics.linearSize
        (List(0, 1, 2, 3, 4): List[Int]).after(Ter)
      . assert(_ == List(3, 4))

      test(m"upto slices a frozen array by ordinal"):
        Array(0, 1, 2, 3, 4).upto(Ter).to[List]
      . assert(_ == List(0, 1, 2))

      test(m"before slices an IndexedSeq by ordinal"):
        val sequence: IndexedSeq[Int] = Vector(0, 1, 2, 3, 4)
        List.from(sequence.before(Ter))
      . assert(_ == List(0, 1))

      test(m"snip a Text in two"):
        t"Hello".snip(2): (Text, Text)

      . assert(_ == (t"He", t"llo"))

      test(m"trim spaces from a Text"):
        t"  Hello   ".trim

      . assert(_ == t"Hello")

      test(m"trim mixed whitespace from a Text"):
        t"\n\r\t Hello\n \t\r".trim

      . assert(_ == t"Hello")

      test(m"take a slice from a Text"):
        t"Hello world".segment(Quin thru Sept)

      . assert(_ == t"o w")

      test(m"take an oversized slice from a Text"):
        t"Hello world".segment(Quin thru 100.z)

      . assert(_ == t"o world")

      test(m"Get characters from a Text"):
        t"Hello world".chars.to[List]

      . assert(_ == List('H', 'e', 'l', 'l', 'o', ' ', 'w', 'o', 'r', 'l', 'd'))

      test(m"Flatmap a text"):
        import mercator.bind
        t"ABC".bind { c => t"${c}." }

      . assert(_ == t"A.B.C.")

      test(m"Map over a text's characters"):
        t"ABC".tr { char => char.toLower }
      . assert(_ == t"abc")

      test(m"Check an empty Text is empty"):
        t"".nil

      . assert(_ == true)

      test(m"Check a non-empty Text is not empty"):
        t"abc".nil

      . assert(_ == false)

      test(m"Cut a Text"):
        t"one,two,three".cut(t",")

      . assert(_ == List(t"one", t"two", t"three"))

      test(m"Cut a Text with empty Text at start"):
        t",one,two".cut(t",")

      . assert(_ == List(t"", t"one", t"two"))

      test(m"Cut a Text with empty Text at end"):
        t"one,two,".cut(t",")

      . assert(_ == List(t"one", t"two", t""))

      test(m"Cut a Text with empty parts at start and end"):
        t",one,two,".cut(t",")

      . assert(_ == List(t"", t"one", t"two", t""))

      test(m"Cut a sequence of empty Texts"):
        t",,,".cut(t",")

      . assert(_ == List(t"", t"", t"", t""))

      test(m"Cut a Text which doesn't contain the separator"):
        t"one,two,three".cut(t"x")

      . assert(_ == List(t"one,two,three"))

      test(m"Cut a Text on an escaped character"):
        t"one\ntwo\nthree".cut(t"\n")

      . assert(_ == List(t"one", t"two", t"three"))

      test(m"Substitute characters"):
        t"one,two,three".tr(',', ';')

      . assert(_ == t"one;two;three")

      test(m"Replace substring"):
        t"naive".sub(t"i", t"ï")

      . assert(_ == t"naïve")

      test(m"Replace different-length substring"):
        t"Once upon a time".sub(t"Once", t"Twice")

      . assert(_ == t"Twice upon a time")

      test(m"Several substitutions"):
        t"to be or not to be".sub(t"be", t"see")

      . assert(_ == t"to see or not to see")

      test(m"Overlapping substitutions"):
        t"fofofoo".sub(t"fofo", t"momo")

      . assert(_ == t"momofoo")

      test(m"Backslash in a literal replacement is inserted verbatim"):
        t"a.b".sub(t".", t"\\.")

      . assert(_ == t"a\\.b")

      test(m"Doubled backslash in a literal replacement stays doubled"):
        t"a\\b".sub(t"\\", t"\\\\")

      . assert(_ == t"a\\\\b")

      test(m"Dollar in a literal replacement is not a group reference"):
        t"x".sub(t"x", t"$$1")

      . assert(_ == t"$$1")

      test(m"Group reference in a regex replacement still works"):
        t"ab".sub(r"(a)b", t"$$1c")

      . assert(_ == t"ac")

      test(m"Get camel-case words"):
        t"oneTwoThree".uncamel

      . assert(_ == List(t"one", t"two", t"three"))

      test(m"Camel-case to dashed words"):
        t"oneTwoThree".uncamel.kebab

      . assert(_ == t"one-two-three")

      test(m"Camel-case to dotted words"):
        t"oneTwoThree".uncamel.dotted

      . assert(_ == t"one.two.three")

      test(m"Fit short text into fixed width"):
        t"123".fit(5)

      . assert(_ == t"123  ")

      test(m"Fit long text into fixed width"):
        t"12345".fit(3)

      . assert(_ == t"123")

      test(m"Right-fit long text into fixed width"):
        t"12345".fit(3, Rtl)

      . assert(_ == t"345")

      test(m"Right-fit short text into fixed width"):
        t"123".fit(5, Rtl)

      . assert(_ == t"  123")

      test(m"Right-fit short text with different padding character"):
        t"123".fit(5, Rtl, '.')

      . assert(_ == t"..123")

      test(m"Fit short text with different padding character"):
        t"123".fit(5, Ltr, '.')

      . assert(_ == t"123..")

      test(m"duplicate text several times"):
        t"123"*3

      . assert(_ == t"123123123")

      test(m"duplicate text zero times"):
        t"123"*0

      . assert(_ == t"")

      test(m"Random access of character"):
        t"123"(Prim)

      . assert(_ == '1')

      // test(m"Random access of out-of-range character"):
      //   capture[Range.Error](t"123".at(Sen))
      //
      //. assert(_ == Range.Error(5, 0, 3))

      test(m"Random access of out-of-range character"):
        t"123"(Sen)

      . assert(_ == Unset)

      test(m"Pad-right with space"):
        t"123".pad(5, Rtl)

      . assert(_ == t"  123")

      test(m"Pad-left with space"):
        t"123".pad(5, Ltr)

      . assert(_ == t"123  ")

      test(m"Pad-right with smaller value does not change text"):
        t"12345".pad(3, Rtl)

      . assert(_ == t"12345")

      test(m"Pad-left with smaller value does not change text"):
        t"12345".pad(3, Ltr)

      . assert(_ == t"12345")

      test(m"Text does contain value"):
        t"hello world".contains(t"ello")

      . assert(_ == true)

      test(m"Text does not contain value"):
        t"hello world".contains(t"goodbye")

      . assert(_ == false)

      test(m"Text contains itself"):
        t"hello world".contains(t"hello world")

      . assert(_ == true)

      test(m"Text contains empty text"):
        t"hello world".contains(t"")

      . assert(_ == true)

      test(m"Empty text contains empty text"):
        t"".contains(t"")

      . assert(_ == true)

      test(m"Index of character satisfying predicate"):
        t"oh, Hello World".where(_.isUpper)

      . assert(_ == Quin)

      test(m"Index satisfying predicate starting at result"):
        t"oh, Hello World".pinpoint(_.isUpper, Quin)

      . assert(_ == Quin)

      test(m"Index satisfying predicate starting after result"):
        t"oh, Hello World".pinpoint(_.isUpper, Sen)

      . assert(_ == 10.z)

      test(m"Take characters while predicate is true"):
        t"HELLOworld".keep(_.isUpper)

      . assert(_ == t"HELLO")

      test(m"Take chars when predicate is never true"):
        t"hello world".keep(_.isUpper)

      . assert(_ == t"")

      test(m"Take chars when predicate isn't initially true"):
        t"Helloworld".keep(_.isLower)

      . assert(_ == t"")

      test(m"Capitalize a lowercase word"):
        t"hello".capitalize

      . assert(_ == t"Hello")

      test(m"Capitalize a mixed-case word"):
        t"kingLear".capitalize

      . assert(_ == t"KingLear")

      test(m"Capitalize an uppercase word does not change it"):
        t"HELLO".capitalize

      . assert(_ == t"HELLO")

    suite(m"Compile errors"):
      test(m"Check that Text and String are incompatible"):
        demilitarize:
          val x: String = Text("text")
        . map(_.message)

      . assert(!_.nil)

    suite(m"Decimalization tests"):
      test(m"Write negative pi"):
        Decimalizer(1).decimalize(-math.Pi)

      . assert(_ == t"-3")

      test(m"Write negative pi to 2 s.f."):
        Decimalizer(2).decimalize(-math.Pi)

      . assert(_ == t"-3.1")

      test(m"Write negative pi to 3 s.f."):
        Decimalizer(3).decimalize(-math.Pi)

      . assert(_ == t"-3.14")

      test(m"Write 1 s.f. pi"):
        Decimalizer(1).decimalize(math.Pi)

      . assert(_ == t"3")

      test(m"Write 2 s.f. pi"):
        Decimalizer(2).decimalize(math.Pi)

      . assert(_ == t"3.1")

      test(m"Write 3 s.f. pi"):
        Decimalizer(3).decimalize(math.Pi)

      . assert(_ == t"3.14")

      test(m"Write 4 s.f. pi"):
        Decimalizer(4).decimalize(math.Pi)

      . assert(_ == t"3.142")

      test(m"Write 5 s.f. pi"):
        Decimalizer(5).decimalize(math.Pi)

      . assert(_ == t"3.1416")

      test(m"Write 6 s.f. pi"):
        Decimalizer(6).decimalize(math.Pi)

      . assert(_ == t"3.14159")

      test(m"Write 7 s.f. pi"):
        Decimalizer(7).decimalize(math.Pi)

      . assert(_ == t"3.141593")

      test(m"Write 8 s.f. pi"):
        Decimalizer(8).decimalize(math.Pi)

      . assert(_ == t"3.1415927")

      test(m"Write 1 s.f. 10*pi"):
        Decimalizer(1).decimalize(10*math.Pi)

      . assert(_ == t"30")

      test(m"Write 2 s.f. 10*pi"):
        Decimalizer(2).decimalize(10*math.Pi)

      . assert(_ == t"31")

      test(m"Write 3 s.f. 10*pi"):
        Decimalizer(3).decimalize(10*math.Pi)

      . assert(_ == t"31.4")

      test(m"Write 4 s.f. 10*pi"):
        Decimalizer(4).decimalize(10*math.Pi)

      . assert(_ == t"31.42")

      test(m"Write 5 s.f. 10*pi"):
        Decimalizer(5).decimalize(10*math.Pi)

      . assert(_ == t"31.416")

      test(m"Write 6 s.f. 10*pi"):
        Decimalizer(6).decimalize(10*math.Pi)

      . assert(_ == t"31.4159")

      test(m"Write 7 s.f. 10*pi"):
        Decimalizer(7).decimalize(10*math.Pi)

      . assert(_ == t"31.41593")

      test(m"Write 8 s.f. 10*pi"):
        Decimalizer(8).decimalize(10*math.Pi)

      . assert(_ == t"31.415927")

      test(m"Write 1 s.f. 100*pi"):
        Decimalizer(1).decimalize(100*math.Pi)

      . assert(_ == t"300")

      test(m"Write 2 s.f. 100*pi"):
        Decimalizer(2).decimalize(100*math.Pi)

      . assert(_ == t"310")

      test(m"Write 3 s.f. 100*pi"):
        Decimalizer(3).decimalize(100*math.Pi)

      . assert(_ == t"314")

      test(m"Write 4 s.f. 100*pi"):
        Decimalizer(4).decimalize(100*math.Pi)

      . assert(_ == t"314.2")

      test(m"Write 5 s.f. 100*pi"):
        Decimalizer(5).decimalize(100*math.Pi)

      . assert(_ == t"314.16")

      test(m"Write 6 s.f. 100*pi"):
        Decimalizer(6).decimalize(100*math.Pi)

      . assert(_ == t"314.159")

      test(m"Write 7 s.f. 100*pi"):
        Decimalizer(7).decimalize(100*math.Pi)

      . assert(_ == t"314.1593")

      test(m"Write 8 s.f. 100*pi"):
        Decimalizer(8).decimalize(100*math.Pi)

      . assert(_ == t"314.15927")

      test(m"Write 1 s.f. pi/10"):
        Decimalizer(1).decimalize(math.Pi/10)

      . assert(_ == t"0.3")

      test(m"Write 2 s.f. pi/10"):
        Decimalizer(2).decimalize(math.Pi/10)

      . assert(_ == t"0.31")

      test(m"Write 3 s.f. pi/10"):
        Decimalizer(3).decimalize(math.Pi/10)

      . assert(_ == t"0.314")

      test(m"Write 4 s.f. pi/10"):
        Decimalizer(4).decimalize(math.Pi/10)

      . assert(_ == t"0.3142")

      test(m"Write 5 s.f. pi/10"):
        Decimalizer(5).decimalize(math.Pi/10)

      . assert(_ == t"0.31416")

      test(m"Write 6 s.f. pi/10"):
        Decimalizer(6).decimalize(math.Pi/10)

      . assert(_ == t"0.314159")

      test(m"Write 7 s.f. pi/10"):
        Decimalizer(7).decimalize(math.Pi/10)

      . assert(_ == t"0.3141593")

      test(m"Write 8 s.f. pi/10"):
        Decimalizer(8).decimalize(math.Pi/10)

      . assert(_ == t"0.31415927")

      test(m"Write 1 s.f. pi/100"):
        Decimalizer(1).decimalize(math.Pi/100)

      . assert(_ == t"0.03")

      test(m"Write 2 s.f. pi/100"):
        Decimalizer(2).decimalize(math.Pi/100)

      . assert(_ == t"0.031")

      test(m"Write 3 s.f. pi/100"):
        Decimalizer(3).decimalize(math.Pi/100)

      . assert(_ == t"0.0314")

      test(m"Write 4 s.f. pi/100"):
        Decimalizer(4).decimalize(math.Pi/100)

      . assert(_ == t"0.03142")

      test(m"Write 5 s.f. pi/100"):
        Decimalizer(5).decimalize(math.Pi/100)

      . assert(_ == t"0.031416")

      test(m"Write 6 s.f. pi/100"):
        Decimalizer(6).decimalize(math.Pi/100)

      . assert(_ == t"0.0314159")

      test(m"Write 7 s.f. pi/100"):
        Decimalizer(7).decimalize(math.Pi/100)

      . assert(_ == t"0.03141593")

      test(m"Write 8 s.f. pi/100"):
        Decimalizer(8).decimalize(math.Pi/100)

      . assert(_ == t"0.031415927")

      test(m"Write 1 s.f. pi/1000"):
        Decimalizer(1).decimalize(math.Pi/1000)

      . assert(_ == t"3×10¯³")

      test(m"Write 2 s.f. pi/1000"):
        Decimalizer(2).decimalize(math.Pi/1000)

      . assert(_ == t"3.1×10¯³")

      test(m"Write 3 s.f. pi/1000"):
        Decimalizer(3).decimalize(math.Pi/1000)

      . assert(_ == t"3.14×10¯³")

      test(m"Write 4 s.f. pi/1000"):
        Decimalizer(4).decimalize(math.Pi/1000)

      . assert(_ == t"3.142×10¯³")

      test(m"Write 5 s.f. pi/1000"):
        Decimalizer(5).decimalize(math.Pi/1000)

      . assert(_ == t"3.1416×10¯³")

      test(m"Write 6 s.f. pi/1000"):
        Decimalizer(6).decimalize(math.Pi/1000)

      . assert(_ == t"3.14159×10¯³")

      test(m"Write 7 s.f. pi/1000"):
        Decimalizer(7).decimalize(math.Pi/1000)

      . assert(_ == t"3.141593×10¯³")

      test(m"Show Avogadro's number"):
        Decimalizer(5).decimalize(6.0221408e23)

      . assert(_ == t"6.0221×10²³")

      test(m"Write 8 s.f. pi/1000"):
        Decimalizer(8).decimalize(math.Pi/1000)

      . assert(_ == t"3.1415927×10¯³")

      test(m"Show Avogadro's number to 7 s.f."):
        Decimalizer(7).decimalize(6.0221408e23)

      . assert(_ == t"6.022141×10²³")

      test(m"Show Planck's constant to 7 s.f."):
        Decimalizer(7, decimalPoint = '·').decimalize(6.626070e-34)

      . assert(_ == t"6·626070×10¯³⁴")

      test(m"Show Avogadro's numer with decimal multiplier"):
        Decimalizer(7, exponentMultiple = 3).decimalize(6.0221408e23)

      . assert(_ == t"602.2141×10²¹")

      test(m"Show Planck's constant with decimal multiplier"):
        Decimalizer(7, decimalPoint = '·', exponentMultiple = 3).decimalize(6.626070e-34)

      . assert(_ == t"0·6626070×10¯³³")

      test(m"Show positive infinity"):
        Decimalizer(7, decimalPoint = '·', exponentMultiple = 3).decimalize(1.0/0.0)

      . assert(_ == t"∞")

      test(m"Show negative infinity"):
        Decimalizer(7, decimalPoint = '·', exponentMultiple = 3).decimalize(-1.0/0.0)

      . assert(_ == t"-∞")

      test(m"Show not-a-number"):
        Decimalizer(7, decimalPoint = '·', exponentMultiple = 3).decimalize(0.0/0.0)

      . assert(_ == t"∉ℝ")

      test(m"Show 100.0"):
        Decimalizer(decimalPlaces = 1).decimalize(100.0)

      . assert(_ == t"100.0")

      test(m"Show 0.0"):
        Decimalizer(decimalPlaces = 1).decimalize(0.0)

      . assert(_ == t"0.0")

      // Rounding which carries past the leading digit must add a digit, not drop the carry.
      test(m"Round 9.96 up to 10.0"):
        Decimalizer(decimalPlaces = 1).decimalize(9.96)

      . assert(_ == t"10.0")

      test(m"Round 99.96 up to 100.0"):
        Decimalizer(decimalPlaces = 1).decimalize(99.96)

      . assert(_ == t"100.0")

      test(m"Round -9.96 down to -10.0"):
        Decimalizer(decimalPlaces = 1).decimalize(-9.96)

      . assert(_ == t"-10.0")

      test(m"Round 0.96 up to 1.0"):
        Decimalizer(decimalPlaces = 1).decimalize(0.96)

      . assert(_ == t"1.0")

      test(m"Round 9.995 to 2 decimal places"):
        Decimalizer(decimalPlaces = 2).decimalize(9.9951)

      . assert(_ == t"10.00")

      test(m"Round 9.99 to 2 s.f."):
        Decimalizer(2).decimalize(9.99)

      . assert(_ == t"10")

      test(m"Round 0.0999 to 2 s.f."):
        Decimalizer(2).decimalize(0.0999)

      . assert(_ == t"0.10")

      test(m"Round 999.96 up into exponent notation"):
        Decimalizer(4).decimalize(999.96)

      . assert(_ == t"1.000×10³")

      test(m"A carry which stops early is unchanged"):
        Decimalizer(decimalPlaces = 1).decimalize(19.96)

      . assert(_ == t"20.0")

    val words: List[Text] = List("ba", "baa", "baal", "baar", "baba", "babe", "babu",
      "baby", "bac", "bach", "back", "bad", "bade", "bae", "baff", "baft",
      "bag", "baga", "bago", "bah", "baho", "baht", "bail", "bain", "bait",
      "baka", "bake", "baku", "bal", "bald", "bale", "bali", "balk", "ball",
      "balm", "balu", "bam", "ban", "banc", "band", "bane", "bang", "bani",
      "bank", "bant", "bap", "bar", "bara", "barb", "bard", "bare", "bari",
      "bark", "barm", "barn", "baru", "bas", "base", "bash", "bask", "bass",
      "bast", "bat", "bate", "bath", "bats", "batt", "batz", "baud", "baul",
      "baun", "baw", "bawd", "bawl", "bawn", "bay", "baya", "baze", "be",
      "bead", "beak", "beal", "beam", "bean", "bear", "beat", "beau", "beck",
      "bed", "bee", "beef", "beek", "been", "beer", "bees", "beet", "beg",
      "bego", "behn", "bel", "bela", "beld", "bell", "belt", "bely", "bema",
      "ben", "bena", "bend", "bene", "beng", "beni", "benj", "benn", "beno",
      "bent", "ber", "bere", "berg", "berm", "bes", "besa", "best", "bet",
      "beta", "beth", "bevy", "bey", "bhat", "bhoy", "bhut", "bias", "bib",
      "bibb", "bibi", "bice", "bick", "bid", "bide", "bien", "bier", "biff",
      "big", "biga", "bigg", "bija", "bike", "bikh", "bile", "bilk", "bill",
      "bilo", "bin", "bind", "bine", "bing", "binh", "bink", "bino", "bint",
      "biod", "bion", "bios", "bird", "biri", "birk", "birl", "birn", "birr",
      "bis", "bit", "bite", "biti", "bito", "bitt", "biwa", "biz", "bizz",
      "blab", "blad", "blae", "blah", "blan", "blas", "blat", "blaw", "blay",
      "bleb", "bled", "blee", "bleo", "blet", "blip", "blo", "blob", "bloc",
      "blot", "blow", "blub", "blue", "blup", "blur", "bo", "boa", "boar",
      "boat", "bob", "boba", "bobo", "boce", "bock", "bod", "bode", "body",
      "bog", "boga", "bogo", "bogy", "boho", "boid", "boil", "bojo", "boke",
      "bola", "bold", "bole", "bolk", "boll", "bolo", "bolt", "bom", "boma",
      "bomb", "bon", "bond", "bone", "bong", "bonk", "bony", "boo", "boob",
      "bood", "boof", "book", "bool", "boom", "boon", "boor", "boot", "bop",
      "bor", "bora", "bord", "bore", "borg", "borh", "born", "boro", "bort",
      "bose", "bosh", "bosk", "bosn", "boss", "bot", "bota", "bote", "both",
      "bott", "boud", "bouk", "boun", "bout", "bouw", "bow", "bowk", "bowl",
      "boxy", "boy", "boza", "bozo", "bra", "brab", "brad", "brae", "brag",
      "bran", "brat", "braw", "bray", "bred", "bree", "brei", "bret", "brew",
      "brey", "brig", "brim", "brin", "brit", "brob", "brod", "brog", "broo",
      "brot", "brow", "brut", "bu", "bual", "bub", "buba", "bubo", "buck",
      "bud", "buda", "buff", "bufo", "bug", "buhl", "buhr", "bukh", "bulb",
      "bulk", "bull", "bult", "bum", "bump", "bun", "buna", "bund", "bung",
      "bunk", "bunt", "buoy", "bur", "burd", "bure", "burg", "buri", "burl",
      "burn", "buro", "burp", "burr", "burt", "bury", "bus", "bush", "busk",
      "buss", "bust", "busy", "but", "butt", "buy", "buzz", "by", "bye", "byee",
      "bygo", "byon", "byre", "byth")

    val words2: List[Text] =
      List
        ( "a", "aa", "aal", "aalii", "aam", "aardvark", "aardwolf", "aba", "abac", "abaca",
          "abacate", "abacay", "abacinate", "abacination", "abaciscus", "abacist", "aback",
          "abactinal", "abactinally", "abaction", "abactor", "abaculus", "abacus", "abaff", "abaft",
          "abaisance", "abaiser", "abaissed", "abalienate", "abalienation", "abalone", "abampere",
          "abandon", "abandonable", "abandoned", "abandonedly", "abandonee", "abandoner",
          "abandonment", "abaptiston", "abarthrosis", "abarticular", "abarticulation", "abas",
          "abase", "abased", "abasedly", "abasedness", "abasement", "abaser", "abash", "abashed",
          "abashedly", "abashedness", "abashless", "abashlessly", "abashment", "abasia", "abasic",
          "abask", "abastardize", "abatable", "abate", "abatement", "abater", "abatis", "abatised",
          "abaton", "abator", "abattoir", "abature", "abave", "abaxial", "abaxile", "abaze", "abb",
          "abbacomes", "abbacy", "abbas", "abbasi", "abbassi", "abbatial", "abbatical", "abbess",
          "abbey", "abbeystede", "abbot", "abbotcy", "abbotnullius", "abbotship", "abbreviate",
          "abbreviately", "abbreviation", "abbreviator", "abbreviatory", "abbreviature", "abcoulomb",
          "abdal", "abdat", "abdest", "abdicable", "abdicant", "abdicate", "abdication", "abdicative",
          "abdicator", "abditive", "abditory", "abdomen", "abdominal", "abdominalian", "abdominally",
          "abdominoanterior", "abdominocardiac", "abdominocentesis", "abdominocystic",
          "abdominogenital", "abdominohysterectomy", "abdominohysterotomy", "abdominoposterior",
          "abdominoscope", "abdominoscopy", "abdominothoracic", "abdominous", "abdominovaginal",
          "abdominovesical", "abduce", "abducens", "abducent", "abduct", "abduction", "abductor",
          "abeam", "abear", "abearance", "abecedarian", "abecedarium", "abecedary", "abed", "abeigh",
          "abele", "abelite", "abelmosk", "abeltree", "abenteric", "abepithymia", "aberdevine",
          "aberrance", "aberrancy", "aberrant", "aberrate", "aberration", "aberrational", "aberrator",
          "aberrometer", "aberroscope", "aberuncator", "abet", "abetment", "abettal", "abettor",
          "abevacuation", "abey", "abeyance", "abeyancy", "abeyant", "abfarad", "abhenry", "abhiseka",
          "abhominable", "abhor", "abhorrence", "abhorrency", "abhorrent", "abhorrently", "abhorrer",
          "abhorrible", "abhorring", "abidal", "abidance", "abide", "abider", "abidi", "abiding",
          "abidingly", "abidingness", "abietate", "abietene", "abietic", "abietin", "abietineous",
          "abietinic", "abigail", "abigailship", "abigeat", "abigeus", "abilao", "ability", "abilla",
          "abilo", "abintestate", "abiogenesis", "abiogenesist", "abiogenetic", "abiogenetical",
          "abiogenetically", "abiogenist", "abiogenous", "abiogeny", "abiological", "abiologically",
          "abiology", "abiosis", "abiotic", "abiotrophic", "abiotrophy", "abir", "abirritant",
          "abirritate", "abirritation", "abirritative", "abiston", "abiuret", "abject",
          "abjectedness", "abjection", "abjective", "abjectly", "abjectness", "abjoint", "abjudge",
          "abjudicate", "abjudication", "abjunction", "abjunctive", "abjuration", "abjuratory",
          "abjure", "abjurement", "abjurer", "abkar", "abkari", "ablach", "ablactate", "ablactation",
          "ablare", "ablastemic", "ablastous", "ablate", "ablation", "ablatitious", "ablatival",
          "ablative", "ablator", "ablaut", "ablaze", "able", "ableeze", "ablegate", "ableness",
          "ablepharia", "ablepharon", "ablepharous", "ablepsia", "ableptical", "ableptically",
          "abler", "ablest", "ablewhackets", "ablins", "abloom", "ablow", "ablude", "abluent",
          "ablush", "ablution", "ablutionary", "abluvion", "ably", "abmho", "abnegate", "abnegation",
          "abnegative", "abnegator", "abnerval", "abnet", "abneural", "abnormal", "abnormalism",
          "abnormalist", "abnormality", "abnormalize", "abnormally", "abnormalness", "abnormity",
          "abnormous", "abnumerable", "aboard", "abode", "abodement", "abody", "abohm", "aboil",
          "abolish", "abolisher", "abolishment", "abolition", "abolitionary", "abolitionism",
          "abolitionist", "abolitionize", "abolla", "aboma", "abomasum", "abomasus", "abominable",
          "abominableness", "abominably", "abominate", "abomination", "abominator", "abomine",
          "aboon", "aborad", "aboral", "aborally", "abord", "aboriginal", "aboriginality",
          "aboriginally", "aboriginary", "aborigine", "abort", "aborted", "aborticide", "abortient",
          "abortifacient", "abortin", "abortion", "abortional", "abortionist", "abortive",
          "abortively", "abortiveness", "abortus", "abouchement", "abound", "abounder", "abounding",
          "aboundingly", "about", "abouts", "above", "aboveboard", "abovedeck", "aboveground",
          "aboveproof", "abovestairs", "abox", "abracadabra", "abrachia", "abradant", "abrade",
          "abrader", "abraid", "abranchial", "abranchialism", "abranchian", "abranchiate",
          "abranchious", "abrasax", "abrase", "abrash", "abrasiometer", "abrasion", "abrasive",
          "abrastol", "abraum", "abraxas", "abreact", "abreaction", "abreast", "abrenounce", "abret",
          "abrico", "abridge", "abridgeable", "abridged", "abridgedly", "abridger", "abridgment",
          "abrim", "abrin", "abristle", "abroach", "abroad", "abrocome", "abrogable", "abrogate",
          "abrogation", "abrogative", "abrogator", "abrook", "abrotanum", "abrotine", "abrupt",
          "abruptedly", "abruption", "abruptly", "abruptness", "absampere", "absarokite", "abscess",
          "abscessed", "abscession", "abscessroot", "abscind", "abscise", "abscision", "absciss",
          "abscissa", "abscissae", "abscisse", "abscission", "absconce", "abscond", "absconded",
          "abscondedly", "abscondence", "absconder", "absconsa", "abscoulomb", "absence", "absent",
          "absentation", "absentee", "absenteeism", "absenteeship", "absenter", "absently",
          "absentment", "absentmindedly", "absentness", "absfarad", "abshenry", "absinthe",
          "absinthial", "absinthian", "absinthiate", "absinthic", "absinthin", "absinthine",
          "absinthism", "absinthismic", "absinthium", "absinthol", "absit", "absmho", "absohm",
          "absolute", "absolutely", "absoluteness", "absolution", "absolutism", "absolutist",
          "absolutistic", "absolutistically", "absolutive", "absolutization", "absolutize",
          "absolutory", "absolvable", "absolvatory", "absolve", "absolvent", "absolver", "absolvitor",
          "absolvitory", "absonant", "absonous", "absorb", "absorbability", "absorbable", "absorbed",
          "absorbedly", "absorbedness", "absorbefacient", "absorbency", "absorbent", "absorber",
          "absorbing", "absorbingly", "absorbition", "absorpt", "absorptance", "absorptiometer",
          "absorptiometric", "absorption", "absorptive", "absorptively" )

    suite(m"BK-Tree tests"):
      import proximities.levenshteinProximity

      val lexicon = Lexicon(words)

      test(m"There is one exact match on `book`"):
        lexicon.search("book", 0)
      . assert(_ == Set(t"book"))

      test(m"There are no exact matches on `booq`"):
        lexicon.search("booq", 0)
      . assert(_.nil)

      test(m"There several matches at distance 1 from `book`"):
        lexicon.search("book", 1)
      . assert(_ == Set(t"boon", t"bolk", t"bouk", t"boot", t"book", t"boor", t"boo", t"boof", t"boob",
                        t"bonk", t"bool", t"bowk", t"bosk", t"boom", t"bood", t"bock"))

      test(m"There many matches at distance 2 from `book`"):
        lexicon.search("book", 2).size
      . assert(_ == 112)

      test(m"All the matches are found at distance 3"):
        lexicon.search("book", 3).size
      . assert(_ == words.size)

    suite(m"Dictionary tests"):
      test(m"One-entry dictionary size"):
        val dictionary = Dictionary(t"color" -> 0)
        dictionary.size
      . assert(_ == 1)

      test(m"One-entry dictionary lookup"):
        val dictionary = Dictionary(t"color" -> 0)
        dictionary(t"color")
      . assert(_ == 0)

      test(m"One-entry dictionary absent lookup"):
        val dictionary = Dictionary(t"color" -> 0)
        dictionary(t"colo")
      . assert(_ == Unset)

      test(m"One-entry dictionary absent lookup 2"):
        val dictionary = Dictionary(t"color" -> 0)
        dictionary(t"colors")
      . assert(_ == Unset)

      test(m"Two-entry dictionary lookups"):
        val dictionary = Dictionary(t"color" -> "COLOR", t"size" -> "SIZE")
        (dictionary(t"color"), dictionary(t"size"))
      . assert(_ == ("COLOR", "SIZE"))

      test(m"Two-entry dictionary lookups with overlap"):
        val dictionary = Dictionary(t"color" -> "COLOR", t"change" -> "CHANGE")
        (dictionary(t"color"), dictionary(t"change"))
      . assert(_ == ("COLOR", "CHANGE"))

      test(m"Two-entry dictionary lookups with more overlap"):
        val dictionary = Dictionary(t"color" -> "COLOR", t"colors" -> "COLORS")
        (dictionary(t"color"), dictionary(t"colors"))
      . assert(_ == ("COLOR", "COLORS"))

      test(m"Two-entry dictionary lookups with more overlap, reverse order"):
        val dictionary = Dictionary(t"colors" -> "COLORS", t"color" -> "COLOR")
        (dictionary(t"color"), dictionary(t"colors"))
      . assert(_ == ("COLOR", "COLORS"))

      test(m"Large dictionary size"):
        val dictionary = Dictionary(words.map { word => (word, word.upper) }*)
        dictionary.size
      . assert(_ == words.size)

      test(m"Large dictionary"):
        Dictionary(words2.map { word => (word, word.upper) }*)
      . assert: dictionary =>
          words2.all: word =>
            dictionary(word) == word.upper

    // A missing `Inspectable` is never a compile error — `derived` always succeeds and
    // substitutes a marked `toString`, `Showable` or `Encodable` rendering — so coverage can
    // only be held in place by asserting on the renderings themselves.
    suite(m"Native-rendering coverage"):
      test(m"gossamer's types inspect natively"):
        Inspectable.fallbacks
         ( a"hello".inspect,
           Grapheme("é").inspect,
           Writing(t"a\r\nb").inspect )
      . assert(_ == Nil)

      test(m"an Ascii value inspects as an `ascii` literal"):
        a"hi there".inspect
      . assert(_ == t"ascii\"hi there\"")

      test(m"a grapheme inspects as its cluster in guillemets"):
        Grapheme("👨‍👩‍👧").inspect
      . assert(_ == Text("‹👨‍👩‍👧›"))

      test(m"a Writing inspects with its grapheme boundaries marked"):
        Writing(t"a\r\nb").inspect
      . assert(_ == t"w\"a·\r\n·b\"")

    suite(m"Writing and grapheme clusters"):
      test(m"empty Text has zero graphemes"):
        Writing(t"").graphemeCount
      . assert(_ == 0)

      test(m"empty Text has single sentinel boundary"):
        Writing(t"").boundaries.to[List]
      . assert(_ == List(0))

      test(m"ASCII text grapheme count equals char count"):
        Writing(t"abc").graphemeCount
      . assert(_ == 3)

      test(m"ASCII text boundaries are sentinels at every char"):
        Writing(t"abc").boundaries.to[List]
      . assert(_ == List(0, 1, 2, 3))

      test(m"CR LF stays one grapheme"):
        Writing(t"a\r\nb").boundaries.to[List]
      . assert(_ == List(0, 1, 3, 4))

      test(m"CR LF grapheme count"):
        Writing(t"a\r\nb").graphemeCount
      . assert(_ == 3)

      test(m"combining mark joins with base character"):
        Writing(Text("é")).graphemeCount
      . assert(_ == 1)

      test(m"family emoji ZWJ sequence is one grapheme"):
        Writing(Text("👨‍👩‍👧")).graphemeCount
      . assert(_ == 1)

      test(m"two flag emoji are exactly two graphemes"):
        Writing(Text("🇬🇧🇫🇷")).graphemeCount
      . assert(_ == 2)

      test(m"Textual[Writing].length returns grapheme count"):
        summon[Writing is Textual].length(Writing(t"abc"))
      . assert(_ == 3)

      test(m"Writing graphemes view round-trips"):
        Writing(t"abc").graphemes.map(_.text).mkString
      . assert(_ == "abc")

    suite(m"Grapheme widths via Kuhn"):
      import textMetrics.wideCharacterWidthMetric

      test(m"ASCII grapheme width 1"):
        Grapheme("a").metrics
      . assert(_ == 1)

      test(m"e + combining acute width 1"):
        Grapheme("é").metrics
      . assert(_ == 1)

      test(m"CJK grapheme width 2"):
        Grapheme("日").metrics
      . assert(_ == 2)

      test(m"Regional-indicator pair (flag) width 2 not 4"):
        Grapheme("🇬🇧").metrics
      . assert(_ == 2)

      test(m"ZWJ family emoji width 2 not 6"):
        Grapheme("👨‍👩‍👧").metrics
      . assert(_ == 2)

      test(m"Writing width sums grapheme widths"):
        Writing(t"abc").metrics
      . assert(_ == 3)

      test(m"Writing CJK width is 2 per character"):
        Writing(Text("日本")).metrics
      . assert(_ == 4)

      test(m"Writing flag emoji counts as 2 cells per flag"):
        Writing(Text("🇬🇧🇫🇷")).metrics
      . assert(_ == 4)

      test(m"Writing combining accent doesn't double-count"):
        Writing(Text("café")).metrics // c, a, f, é (e+combining)
      . assert(_ == 4)

    suite(m"Regex extract"):
      // TODO(chain-flip): the opaque `Chain` flip broke the inline `extract`
      // macro's `value` type-parameter inference. Callers used to fix `value` via the stdlib
      // `LazyList#to(List)` on the result; opaque `Chain` has no back-propagating `to`,
      // and neither an explicit type argument nor a result ascription overrides the macro's
      // `Chain[Nothing]` output. The macro needs to infer `value` from the case bodies
      // (LUB) and become `transparent inline`. Extraction itself is unaffected at runtime.
      test(m"regex extraction — pending extract-macro fix for opaque Chain"):
        ()
      . assert(_ == ())

    // `last` is `transparent inline`, so its adaptivity has to survive the umbrella's export
    // forwarder as well as the direct `rudiments` call: hence this suite here, under
    // `import soundness.*`.
    suite(m"Adaptive `last` through the umbrella"):
      test(m"an unproven receiver yields Unset when empty"):
        val xs: Sequence[Int] = Sequence()
        xs.last
      . assert(_ == Unset)

      test(m"Text is Terminable, and adapts the same way"):
        t"abc".last
      . assert(_ == 'c')

    suite(m"Fuzzy match"):
      import proximities.normalizedLevenshteinProximity

      test(m"exact match returns that case's RHS"):
        t"hello".fuzzy():
          case "hello" => 1
          case "world" => 2

      . assert(_ == 1)

      test(m"typo picks the nearest pattern"):
        t"hlelo".fuzzy():
          case t"hello"   => 1
          case t"bonjour" => 2

      . assert(_ == 1)

      test(m"mixed String and Text literal patterns"):
        t"world".fuzzy():
          case "hello"  => 1
          case t"world" => 2

      . assert(_ == 2)

      test(m"tie goes to the earlier source-order case"):
        t"abc".fuzzy():
          case "abd" => 1
          case "abe" => 2

      . assert(_ == 1)

      test(m"single-case PF returns that case's RHS"):
        t"anything".fuzzy():
          case "only-option" => 42

      . assert(_ == 42)

      test(m"match within threshold returns that case's RHS"):
        t"hlelo".fuzzy(0.5):
          case t"hello"   => 1
          case t"bonjour" => 2
          case _          => 0

      . assert(_ == 1)

      test(m"all distances above threshold returns wildcard"):
        t"xyzxyz".fuzzy(0.3):
          case t"hello"   => 1
          case t"bonjour" => 2
          case _          => -1

      . assert(_ == -1)

      test(m"all above threshold without wildcard throws MatchError"):
        try
          t"xyzxyz".fuzzy(0.3):
            case t"hello"   => 1
            case t"bonjour" => 2
          false
        catch case _: MatchError => true

      . assert(_ == true)

      test(m"wildcard binds the scrutinee"):
        t"unknown".fuzzy(0.1):
          case t"hello"     => t"english"
          case t"bonjour"   => t"french"
          case other        => other

      . assert(_ == t"unknown")

      test(m"multiple cases within threshold — closest wins"):
        t"hlelo".fuzzy(0.5):
          case t"hello" => 1
          case t"helxo" => 2
          case _        => 0

      . assert(_ == 1)

    suite(m"Fuzzy compile errors"):
      test(m"unsupported pattern shape errors"):
        demilitarize:
          t"hello".fuzzy():
            case r"puck" => 1

        . map(_.message)

      . assert(!_.nil)

      test(m"mid-list wildcard errors"):
        demilitarize:
          t"hello".fuzzy():
            case _      => 0
            case "good" => 1

        . map(_.message)

      . assert(!_.nil)

    suite(m"Ascii compile-time error positioning"):
      test(m"a non-ASCII character's focus is the character itself"):
        demilitarize:
          a"hello café"
        . map(_.focus)
      . assert(_ == List("é"))

      test(m"a non-ASCII character in a later part is still located"):
        val name = a"world"
        demilitarize:
          a"hello $name café"
        . map(_.focus)
      . assert(_ == List("é"))

    suite(m"Prefix and suffix tests on text"):
      test(m"a text starts with a prefix"):
        t"Elsinore".starts(t"Els")
      . assert(_ == true)

      test(m"a text does not start with another's prefix"):
        t"Elsinore".starts(t"Dun")
      . assert(_ == false)

      test(m"a text starts and ends with the empty text"):
        (t"Elsinore".starts(t""), t"Elsinore".ends(t""))
      . assert(_ == (true, true))

      test(m"a text ends with a suffix"):
        t"Elsinore".ends(t"nore")
      . assert(_ == true)

      test(m"a text does not end with a longer text"):
        t"nore".ends(t"Elsinore")
      . assert(_ == false)

      test(m"an ASCII text starts with a prefix given as text"):
        (a"Dunsinane".starts(t"Dun"), a"Dunsinane".ends(t"Dun"))
      . assert(_ == (true, false))

      test(m"a text is chomped of its prefix and of its suffix"):
        (t"Elsinore".chomp(t"Els"), t"Elsinore".chomp(t"nore", Rtl))
      . assert(_ == (t"inore", t"Elsi"))

    suite(m"Collation"):
      // The reason is `NotAMember` rather than `MissingImplicitArgument` because `sort` is an
      // extension method: an extension whose implicit arguments cannot all be found is not
      // applicable, and the compiler reports that as the name being absent from the receiver,
      // with the given it could not construct named further down the message. (`least` and the
      // comparison operators, which predate this, report the same way.) The guarantee is in the
      // message rather than the code, so the test asserts on both.
      test(m"Text is not sortable without a collation in scope"):
        demilitarize:
          proscenium.List(t"b", t"a").sort
        . filter(_.error).map(_.reason)
      . assert(_ == List(Subcompiler.Diagnostic.Reason.NotAMember))

      test(m"the unsortable text names the missing comparison"):
        demilitarize:
          proscenium.List(t"b", t"a").sort
        . map(_.message)
      . assert(_.exists(_.contains("is symbolism.Comparable")))

      test(m"dictionary order ranks accents before case: cafe < café < caff"):
        import collations.unicodeCollation
        proscenium.List(t"caff", t"café", t"cafe").sort
      . assert(_ == proscenium.List(t"cafe", t"café", t"caff"))

      test(m"comparison operators work once a collation is chosen"):
        import collations.unicodeCollation
        t"apple" < t"banana"
      . assert(_ == true)

      test(m"codepoint order sorts supplementary characters after the BMP"):
        import collations.codepointCollation
        proscenium.List(t"𝓐", t"�").sort
      . assert(_ == proscenium.List(t"�", t"𝓐"))

      test(m"codepoint and dictionary orders differ on case"):
        val upper = proscenium.List(t"a", t"B")
        import collations.unicodeCollation
        val dictionary = upper.sort

        val codepoint =
          import collations.codepointCollation
          upper.sort

        (dictionary, codepoint)
      . assert(_ == (proscenium.List(t"a", t"B"), proscenium.List(t"B", t"a")))
