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

// The edit distance between two texts: the fewest insertions, deletions and substitutions of a
// character which make one from the other.
//
// Where the `CaseSensitivity` is equality, of the characters or of their majuscules, the ends
// which the texts share are left out, since they change nothing, and what remains is measured by
// the bit-parallel algorithm of Myers, as Hyyrö gives it for whole texts. It keeps a column of
// the table as two words, of the places where the column rises by one and where it falls by
// one, and makes each column from the last with a dozen operations on words: sixty-four cells
// of the table at a time, where the table itself fills them one by one.
//
// Any other `CaseSensitivity` need not be an equivalence, so cannot be asked of a character
// once and remembered; the table is filled for it, a row at a time.
private[gossamer] object Levenshtein:
  // The table is quicker than the words for texts this small, which need no index of the
  // pattern's characters.
  private inline val Small = 100

  private inline def at(text: String, index: Int, fold: Boolean): Char =
    if fold
    then Character.toUpperCase(Primitive.charAt(text, index))
    else Primitive.charAt(text, index)

  def distance(left: String, right: String, sensitivity: CaseSensitivity): Int =
    sensitivity.folding match
      case CaseSensitivity.Folding.Bespoke => bespoke(left, right, sensitivity)

      case folding =>
        val fold = folding == CaseSensitivity.Folding.Majuscule
        var leftEnd = left.length
        var rightEnd = right.length
        var start = 0

        while start < leftEnd && start < rightEnd && at(left, start, fold) == at(right, start, fold)
        do start += 1

        while leftEnd > start && rightEnd > start &&
          at(left, leftEnd - 1, fold) == at(right, rightEnd - 1, fold)
        do
          leftEnd -= 1
          rightEnd -= 1

        val leftSize = leftEnd - start
        val rightSize = rightEnd - start

        if leftSize == 0 then rightSize else if rightSize == 0 then leftSize
        else if leftSize <= rightSize then measure(left, right, start, leftSize, rightSize, fold)
        else measure(right, left, start, rightSize, leftSize, fold)

  // The pattern is the shorter text; `m` and `n` are how much of each is measured, from `start`.
  private def measure(pattern: String, text: String, start: Int, m: Int, n: Int, fold: Boolean)
  :   Int =

    if m*n <= Small then table(pattern, text, start, m, n, fold)
    else if m <= 64 then word(index(pattern, start, m, 1, fold), text, start, m, n)
    else words(index(pattern, start, m, (m + 63) >>> 6, fold), text, start, m, n)

  // One row of the table, each cell made from the one above it, the one to its left, and the
  // one above that, which is kept as `diagonal` when the cell above is written over.
  private def table(pattern: String, text: String, start: Int, m: Int, n: Int, fold: Boolean): Int =
    val row: Array[Int]^ = Array.allocate[Int](m + 1)
    var i = 0

    while i <= m do
      row(i) = i
      i += 1

    var j = 0

    while j < n do
      val char = at(text, start + j, fold)
      var diagonal = row.readUnchecked(0)
      row(0) = j + 1
      i = 1

      while i <= m do
        val above = row.readUnchecked(i)
        val beside = row.readUnchecked(i - 1)
        val least = if above < beside then above + 1 else beside + 1

        val substitution =
          if at(pattern, start + i - 1, fold) == char then diagonal else diagonal + 1

        row(i) = if substitution < least then substitution else least
        diagonal = above
        i += 1

      j += 1

    row.readUnchecked(m)

  private def bespoke(left: String, right: String, sensitivity: CaseSensitivity): Int =
    val n = right.length
    val row: Array[Int]^ = Array.allocate[Int](n + 1)
    var j = 0

    while j <= n do
      row(j) = j
      j += 1

    var i = 0

    while i < left.length do
      val char = Primitive.charAt(left, i)
      var diagonal = row.readUnchecked(0)
      row(0) = i + 1
      j = 1

      while j <= n do
        val above = row.readUnchecked(j)
        val beside = row.readUnchecked(j - 1)
        val least = if above < beside then above + 1 else beside + 1

        val substitution =
          if sensitivity.compare(char, Primitive.charAt(right, j - 1))
          then diagonal
          else diagonal + 1

        row(j) = if substitution < least then substitution else least
        diagonal = above
        j += 1

      i += 1

    row.readUnchecked(n)

  // Where each character is in a pattern: a word, or several, whose bit `i` is set if the
  // character is the pattern's `i`th. Characters below 256 index a table; any others are found
  // by hashing, and a key of nought is an empty place, since nought is below 256.
  private class Index
    ( narrow: Array[Long]^{}, keys: Array[Char]^{}, wide: Array[Long]^{}, count: Int,
      fold: Boolean ):

    def apply(char0: Char, word: Int): Long =
      val char = if fold then Character.toUpperCase(char0) else char0

      if char < 256 then narrow.readUnchecked(char*count + word)
      else if keys.length == 0 then 0L
      else
        val mask = keys.length - 1
        var slot = ((char*0x9e3779b1) >>> 7) & mask

        while keys.readUnchecked(slot) != 0 && keys.readUnchecked(slot) != char
        do slot = (slot + 1) & mask

        wide.readUnchecked(slot*count + word)

  private def index(pattern: String, start: Int, m: Int, count: Int, fold: Boolean): Index =
    val narrow: Array[Long]^ = Array.allocate[Long](256*count)
    var beyond = false
    var i = 0

    while i < m do
      val char = at(pattern, start + i, fold)

      if char < 256 then
        val cell = char*count + (i >>> 6)
        narrow(cell) = narrow.readUnchecked(cell) | (1L << (i & 63))
      else
        beyond = true

      i += 1

    // Twice as many places as there could be keys, so that a search for one is short.
    val slots = if !beyond then 0 else if m <= 8 then 16 else Integer.highestOneBit(m*2 - 1)*2
    val keys: Array[Char]^ = Array.allocate[Char](slots)
    val wide: Array[Long]^ = Array.allocate[Long](slots*count)
    i = 0

    while beyond && i < m do
      val char = at(pattern, start + i, fold)

      if char >= 256 then
        var slot = ((char*0x9e3779b1) >>> 7) & (slots - 1)

        while keys.readUnchecked(slot) != 0 && keys.readUnchecked(slot) != char
        do slot = (slot + 1) & (slots - 1)

        keys(slot) = char
        val cell = slot*count + (i >>> 6)
        wide(cell) = wide.readUnchecked(cell) | (1L << (i & 63))

      i += 1

    Index(Array.freeze(narrow), Array.freeze(keys), Array.freeze(wide), count, fold)

  // A pattern of no more than sixty-four characters: a column is a pair of words.
  private def word(index: Index, text: String, start: Int, m: Int, n: Int): Int =
    val last = 1L << (m - 1)
    var rises = -1L
    var falls = 0L
    var score = m
    var j = 0

    while j < n do
      val same = index(Primitive.charAt(text, start + j), 0)
      val diagonal = (((same & rises) + rises) ^ rises) | same | falls
      var up = falls | ~(diagonal | rises)
      var down = diagonal & rises
      if (up & last) != 0L then score += 1
      if (down & last) != 0L then score -= 1
      up = (up << 1) | 1L
      down = down << 1
      rises = down | ~(diagonal | up)
      falls = up & diagonal
      j += 1

    score

  // A longer pattern: a column is a pair of arrays of words, and what is shifted out of the
  // top of one word is carried into the bottom of the next.
  private def words(index: Index, text: String, start: Int, m: Int, n: Int): Int =
    val count = (m + 63) >>> 6
    val last = 1L << ((m - 1) & 63)
    val rises: Array[Long]^ = Array.allocate[Long](count)
    val falls: Array[Long]^ = Array.allocate[Long](count)
    var k = 0

    while k < count do
      rises(k) = -1L
      k += 1

    var score = m
    var j = 0

    while j < n do
      val char = Primitive.charAt(text, start + j)
      var upCarry = 1L
      var downCarry = 0L
      k = 0

      while k < count do
        val rise = rises.readUnchecked(k)
        val fall = falls.readUnchecked(k)
        val same = index(char, k) | downCarry
        val diagonal = (((same & rise) + rise) ^ rise) | same | fall
        var up = fall | ~(diagonal | rise)
        var down = diagonal & rise

        if k == count - 1 then
          if (up & last) != 0L then score += 1
          if (down & last) != 0L then score -= 1

        val upNext = up >>> 63
        val downNext = down >>> 63
        up = (up << 1) | upCarry
        down = (down << 1) | downCarry
        upCarry = upNext
        downCarry = downNext
        rises(k) = down | ~(diagonal | up)
        falls(k) = up & diagonal
        k += 1

      j += 1

    score
