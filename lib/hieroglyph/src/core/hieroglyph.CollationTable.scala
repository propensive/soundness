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
package hieroglyph

import java.io as ji

import anticipation.*
import denominative.*
import fulminate.*
import murmuration.to
import rudiments.*
import rudiments.sortingAlgorithms.timsort
import vacuous.*

// The Unicode Collation Algorithm (UTS #10), version 16.0.0, over the Default Unicode
// Collation Element Table (`allkeys.txt`). Comparison is non-ignorable (variable elements
// keep their weights); sort keys have three levels. Tailored tables are derived with
// `tailor`, which installs each `CollationRule`'s target between its base and the base's
// root successor.
object CollationTable:
  lazy val root: CollationTable =
    val in: ji.InputStream =
      Optional(runtimeClass(this).getResourceAsStream("/hieroglyph/allkeys.txt"))
      . or(remoteUnicodeData("UCA/16.0.0/allkeys.txt"))
      . or(panic(m"could not find hieroglyph/allkeys.txt on the classpath"))

    val entries: Registry[Sequence[Int], Sequence[Long]]^ = Registry()
    val directives: Buffer[(Int, Int, Int)]^ = Buffer()

    scala.io.Source.fromInputStream(in).getLines().foreach: line =>
      val hash = Primitive.indexOf(line, '#')
      val data = if hash >= 0 then Primitive.substring(line, 0, hash) else line

      if Primitive.startsWith(data, "@implicitweights") then
        val semicolon = Primitive.indexOf(data, ';')

        val rangePart =
          Primitive.trim(Primitive.substring(data, Primitive.length("@implicitweights"), semicolon))

        val dots = Primitive.indexOf(rangePart, "..")
        val start = Integer.parseInt(Primitive.substring(rangePart, 0, dots), 16)
        val end = Integer.parseInt(Primitive.substring(rangePart, dots + 2), 16)
        val base = Integer.parseInt(Primitive.trim(Primitive.substring(data, semicolon + 1)), 16)
        directives.add((start, end, base))
      else if !Primitive.isEmpty(data) && !Primitive.startsWith(data, "@") &&
        Primitive.indexOf(data, ';') > 0
      then
        val semicolon = Primitive.indexOf(data, ';')
        val keyPart = Primitive.trim(Primitive.substring(data, 0, semicolon))

        val key: Sequence[Int] =
          Sequence.from:
            val parts = Primitive.split(keyPart, " ").iterator

            parts.filterNot { part => Primitive.isEmpty(part.nn) }.map: part =>
              Integer.parseInt(part.nn, 16)

        val elements: Buffer[Long]^ = Buffer()
        var open = Primitive.indexOf(data, '[', semicolon)

        while open >= 0 do
          val close = Primitive.indexOf(data, ']', open)
          val content = Primitive.substring(data, open + 1, close)
          val variable = Primitive.charAt(content, 0) == '*'
          val fields = Primitive.split(Primitive.substring(content, 1), "\\.")
          val primary = Integer.parseInt(fields(0).nn, 16)
          val secondary = Integer.parseInt(fields(1).nn, 16)
          val tertiary = Integer.parseInt(fields(2).nn, 16)
          elements.add(pack(primary << 8, secondary << 8, tertiary << 8, variable))
          open = Primitive.indexOf(data, '[', close)

        if key.size > 0 then entries(key) = Sequence.freeze(elements)

    // Each directive's subtrahend is the range start of the *first* directive sharing its
    // base primary: the Tangut Supplement shares Tangut's base and subtrahend (UTS #10
    // §10.1.3).
    val firstStarts = Registry[Int, Int]()

    directives.each: (start, _, base) => firstStarts.establish(base)(start)

    val implicitStarts = Array.allocate[Int](directives.size)
    val implicitEnds = Array.allocate[Int](directives.size)
    val implicitBases = Array.allocate[Int](directives.size)
    val implicitSubtrahends = Array.allocate[Int](directives.size)

    var index = 0

    while index < directives.size do
      val directive = directives.read(index)
      implicitStarts(index) = directive(0)
      implicitEnds(index) = directive(1)
      implicitBases(index) = directive(2)
      val base = directive(2)

      implicitSubtrahends(index) =
        firstStarts.at(base).or(panic(m"the implicit base $base has no first range"))

      index += 1

    build
      ( Map.freeze(entries),
        Array.freeze(implicitStarts),
        Array.freeze(implicitEnds),
        Array.freeze(implicitBases),
        Array.freeze(implicitSubtrahends) )

  private def pack(primary: Int, secondary: Int, tertiary: Int, variable: Boolean): Long =
    val variableBit = if variable then 1L << 19 else 0L
    (primary.toLong << 40) | (secondary.toLong << 20) | variableBit | tertiary.toLong

  private def primaryOf(element: Long): Int = (element >>> 40).toInt
  private def secondaryOf(element: Long): Int = ((element >>> 20) & 0xfffff).toInt
  private def tertiaryOf(element: Long): Int = (element & 0x7ffff).toInt

  private def packKey(codepoints: Sequence[Int]): Long =
    var key = 0L
    var shift = 42

    // No more than three codepoints, each in the 21 bits below the last.
    codepoints.each: codepoint =>
      key |= codepoint.toLong << shift
      shift -= 21

    key

  private def build
    ( entries:              Map[Sequence[Int], Sequence[Long]],
      implicitStarts:       Array[Int]^{},
      implicitEnds:         Array[Int]^{},
      implicitBases:        Array[Int]^{},
      implicitSubtrahends:  Array[Int]^{} )
  :   CollationTable =

    val singles: Buffer[(Int, Sequence[Long])]^ = Buffer()
    val contractions: Buffer[(Long, Sequence[Long])]^ = Buffer()
    var singleLength = 0
    var contractionLength = 0
    var maxExpansion = 2

    // The keys are distinct, and so are the packed keys, so each order is the only one.
    entries.each: (key, elements) =>
      if key.size > 3 then panic(m"a collation table key has more than three codepoints")
      maxExpansion = maxExpansion.max(elements.size)

      if key.size == 1 then
        key.each: codepoint => singles.add((codepoint, elements))
        singleLength += elements.size
      else if key.size > 1 then
        contractions.add((packKey(key), elements))
        contractionLength += elements.size

    singles.order(_(0))
    contractions.order(_(0))

    val singleCodepoints = Array.allocate[Int](singles.size)
    val singleOffsets = Array.allocate[Int](singles.size + 1)
    val singleElements = Array.allocate[Long](singleLength)

    var index = 0
    var offset = 0

    singles.each: (codepoint, elements) =>
      singleCodepoints(index) = codepoint
      singleOffsets(index) = offset

      elements.each: element =>
        singleElements(offset) = element
        offset += 1

      index += 1

    singleOffsets(index) = offset

    val contractionKeys = Array.allocate[Long](contractions.size)
    val contractionOffsets = Array.allocate[Int](contractions.size + 1)
    val contractionElements = Array.allocate[Long](contractionLength)

    index = 0
    offset = 0

    contractions.each: (key, elements) =>
      contractionKeys(index) = key
      contractionOffsets(index) = offset

      elements.each: element =>
        contractionElements(offset) = element
        offset += 1

      index += 1

    contractionOffsets(index) = offset

    // The first codepoints of the contractions, each once: they are met in ascending order,
    // since a packed key is never negative and has its first codepoint in its highest bits.
    val starts: Buffer[Int]^ = Buffer()

    contractions.each: (key, _) =>
      val start = (key >>> 42).toInt
      if starts.size == 0 || starts.read(starts.size - 1) != start then starts.add(start)

    val contractionStarts = Array.allocate[Int](starts.size)

    index = 0

    while index < starts.size do
      contractionStarts(index) = starts.read(index)
      index += 1

    CollationTable
      ( Array.freeze(singleCodepoints),
        Array.freeze(singleOffsets),
        Array.freeze(singleElements),
        Array.freeze(contractionKeys),
        Array.freeze(contractionOffsets),
        Array.freeze(contractionElements),
        Array.freeze(contractionStarts),
        implicitStarts,
        implicitEnds,
        implicitBases,
        implicitSubtrahends,
        maxExpansion )

  // Unified_Ideograph codepoints in the CJK Unified Ideographs and CJK Compatibility
  // Ideographs blocks take base FB40; other Unified_Ideograph codepoints (the extension
  // blocks) take FB80; everything else unmapped takes FBC0 (UTS #10 §10.1.2, ranges per
  // Unicode 16.0.0).
  private def hanCore(codepoint: Int): Boolean =
    (codepoint >= 0x4e00 && codepoint <= 0x9fff) ||
      codepoint == 0xfa0e || codepoint == 0xfa0f || codepoint == 0xfa11 ||
      codepoint == 0xfa13 || codepoint == 0xfa14 || codepoint == 0xfa1f ||
      codepoint == 0xfa21 || codepoint == 0xfa23 || codepoint == 0xfa24 ||
      (codepoint >= 0xfa27 && codepoint <= 0xfa29)

  private def hanExtension(codepoint: Int): Boolean =
    (codepoint >= 0x3400 && codepoint <= 0x4dbf) ||
      (codepoint >= 0x20000 && codepoint <= 0x2a6df) ||
      (codepoint >= 0x2a700 && codepoint <= 0x2b739) ||
      (codepoint >= 0x2b740 && codepoint <= 0x2b81d) ||
      (codepoint >= 0x2b820 && codepoint <= 0x2cea1) ||
      (codepoint >= 0x2ceb0 && codepoint <= 0x2ebe0) ||
      (codepoint >= 0x2ebf0 && codepoint <= 0x2ee5d) ||
      (codepoint >= 0x30000 && codepoint <= 0x3134a) ||
      (codepoint >= 0x31350 && codepoint <= 0x323af)

class CollationTable private[hieroglyph]
  ( singleCodepoints:     Array[Int]^{},
    singleOffsets:        Array[Int]^{},
    singleElements:       Array[Long]^{},
    contractionKeys:      Array[Long]^{},
    contractionOffsets:   Array[Int]^{},
    contractionElements:  Array[Long]^{},
    contractionStarts:    Array[Int]^{},
    implicitStarts:       Array[Int]^{},
    implicitEnds:         Array[Int]^{},
    implicitBases:        Array[Int]^{},
    implicitSubtrahends:  Array[Int]^{},
    maxExpansion:         Int ):

  import CollationTable.{pack, primaryOf, secondaryOf, tertiaryOf}

  private def searchInt(array: Array[Int]^{}, value: Int): Int =
    val readable = array
    var low = 0
    var high = readable.length - 1
    var found = -1

    while low <= high do
      val mid = (low + high) >>> 1

      if readable.readUnchecked(mid) == value then
        found = mid
        low = high + 1
      else if readable.readUnchecked(mid) > value then
        high = mid - 1
      else
        low = mid + 1

    found

  private def searchLong(array: Array[Long]^{}, value: Long): Int =
    val readable = array
    var low = 0
    var high = readable.length - 1
    var found = -1

    while low <= high do
      val mid = (low + high) >>> 1

      if readable.readUnchecked(mid) == value then
        found = mid
        low = high + 1
      else if readable.readUnchecked(mid) > value then
        high = mid - 1
      else
        low = mid + 1

    found

  def key(text: Text): Array[Int]^{} = key(Normalization.decompose(text))

  def key(codepoints: Array[Int]^{}): Array[Int]^{} =
    val cps = Normalization.decompose(codepoints)
    val n = cps.length
    val elements = Array.scratch[Long](n*maxExpansion + 1)
    var elementCount = 0
    val consumed = Array.scratch[Boolean](n)
    val singleElementsView = singleElements
    val singleOffsetsView = singleOffsets
    val contractionElementsView = contractionElements
    val contractionOffsetsView = contractionOffsets
    val implicitStartsView = implicitStarts
    val implicitEndsView = implicitEnds
    val implicitBasesView = implicitBases
    val implicitSubtrahendsView = implicitSubtrahends
    var index = 0

    while index < n do
      if !consumed(index) then
        val codepoint = cps.readUnchecked(index)
        var matchKey = codepoint.toLong << 42
        var matchLength = 1

        if searchInt(contractionStarts, codepoint) >= 0 then
          // Longest contiguous match first (UCA S2.1): with keys of at most three
          // codepoints, that means trying length three, then two.
          if index + 2 < n && !consumed(index + 1) && !consumed(index + 2) then
            val key3 =
              matchKey | cps.readUnchecked(index + 1).toLong << 21 |
                cps.readUnchecked(index + 2).toLong

            if searchLong(contractionKeys, key3) >= 0 then
              matchKey = key3
              matchLength = 3
              consumed(index + 1) = true
              consumed(index + 2) = true

          if matchLength == 1 && index + 1 < n && !consumed(index + 1) then
            val key2 = matchKey | cps.readUnchecked(index + 1).toLong << 21

            if searchLong(contractionKeys, key2) >= 0 then
              matchKey = key2
              matchLength = 2
              consumed(index + 1) = true

          // Discontiguous matching (S2.1.1-S2.1.3): a following non-starter, not blocked
          // by an intervening codepoint of equal or higher combining class, may extend the
          // match; an absorbed codepoint is consumed and no longer blocks.
          if matchLength < 3 then
            var scan = index + matchLength
            var lastCcc = 0
            var scanning = true

            while scanning && scan < n && matchLength < 3 do
              if !consumed(scan) then
                val ccc = Normalization.combiningClass(cps.readUnchecked(scan))

                if ccc == 0 then scanning = false
                else if ccc > lastCcc then
                  val extended =
                    if matchLength == 1 then matchKey | cps.readUnchecked(scan).toLong << 21
                    else matchKey | cps.readUnchecked(scan).toLong

                  if searchLong(contractionKeys, extended) >= 0 then
                    matchKey = extended
                    matchLength += 1
                    consumed(scan) = true
                  else
                    lastCcc = ccc
                else
                  lastCcc = ccc

              scan += 1

        if matchLength > 1 then
          val found = searchLong(contractionKeys, matchKey)
          var offset = contractionOffsetsView.readUnchecked(found)
          val end = contractionOffsetsView.readUnchecked(found + 1)

          while offset < end do
            elements(elementCount) = contractionElementsView.readUnchecked(offset)
            elementCount += 1
            offset += 1
        else
          val found = searchInt(singleCodepoints, codepoint)

          if found >= 0 then
            var offset = singleOffsetsView.readUnchecked(found)
            val end = singleOffsetsView.readUnchecked(found + 1)

            while offset < end do
              elements(elementCount) = singleElementsView.readUnchecked(offset)
              elementCount += 1
              offset += 1
          else
            var base = -1
            var subtrahend = 0
            var directive = 0

            while directive < implicitStartsView.length do
              val start = implicitStartsView.readUnchecked(directive)
              val end = implicitEndsView.readUnchecked(directive)

              if codepoint >= start && codepoint <= end then
                base = implicitBasesView.readUnchecked(directive)
                subtrahend = implicitSubtrahendsView.readUnchecked(directive)

              directive += 1

            val aaaa =
              if base >= 0 then base
              else if CollationTable.hanCore(codepoint) then 0xfb40 + (codepoint >>> 15)
              else if CollationTable.hanExtension(codepoint) then 0xfb80 + (codepoint >>> 15)
              else 0xfbc0 + (codepoint >>> 15)

            val bbbb =
              if base >= 0 then (codepoint - subtrahend) | 0x8000 else (codepoint & 0x7fff) | 0x8000

            elements(elementCount) = pack(aaaa << 8, 0x20 << 8, 0x02 << 8, false)
            elements(elementCount + 1) = pack(bbbb << 8, 0, 0, false)
            elementCount += 2

      index += 1

    val keyBuffer = Array.scratch[Int](elementCount*3 + 2)
    var keySize = 0
    var element = 0

    while element < elementCount do
      val weight = primaryOf(elements(element))

      if weight != 0 then
        keyBuffer(keySize) = weight
        keySize += 1

      element += 1

    keyBuffer(keySize) = 0
    keySize += 1
    element = 0

    while element < elementCount do
      val weight = secondaryOf(elements(element))

      if weight != 0 then
        keyBuffer(keySize) = weight
        keySize += 1

      element += 1

    keyBuffer(keySize) = 0
    keySize += 1
    element = 0

    while element < elementCount do
      val weight = tertiaryOf(elements(element))

      if weight != 0 then
        keyBuffer(keySize) = weight
        keySize += 1

      element += 1

    val result = Array.allocate[Int](keySize)
    java.lang.System.arraycopy(keyBuffer, 0, result.raw, 0, keySize)
    Array.freeze(result)

  def compare(left: Text, right: Text): Int = compareKeys(key(left), key(right))

  def compareKeys(left: Array[Int]^{}, right: Array[Int]^{}): Int =
    val leftView = left
    val rightView = right
    val limit = leftView.length.min(rightView.length)
    var index = 0
    var result = 0

    while result == 0 && index < limit do
      if leftView.readUnchecked(index) != rightView.readUnchecked(index)
      then result = if leftView.readUnchecked(index) < rightView.readUnchecked(index) then -1 else 1

      index += 1

    if result == 0 then leftView.length.compare(rightView.length) else result

  def tailor(rules: List[CollationRule]): CollationTable =
    val entries: Registry[Sequence[Int], Sequence[Long]]^ = Registry()
    val singleCodepointsView = singleCodepoints
    val singleOffsetsView = singleOffsets
    val singleElementsView = singleElements
    val contractionKeysView = contractionKeys
    val contractionOffsetsView = contractionOffsets
    val contractionElementsView = contractionElements

    var index = 0

    while index < singleCodepointsView.length do
      val elements: Sequence[Long] =
        Sequence.from:
          (singleOffsetsView.readUnchecked(index) until singleOffsetsView.readUnchecked(index + 1))
          . iterator.map(singleElementsView.readUnchecked(_))

      entries(Sequence(singleCodepointsView.readUnchecked(index))) = elements
      index += 1

    index = 0

    while index < contractionKeysView.length do
      val packed = contractionKeysView.readUnchecked(index)
      val first = (packed >>> 42).toInt
      val second = ((packed >>> 21) & 0x1fffff).toInt
      val third = (packed & 0x1fffff).toInt

      val key: Sequence[Int] =
        if third != 0 then Sequence(first, second, third) else Sequence(first, second)

      val elements: Sequence[Long] =
        Sequence.from:
          ( contractionOffsetsView.readUnchecked(index) until
              contractionOffsetsView.readUnchecked(index + 1) )

          . iterator.map(contractionElementsView.readUnchecked(_))

      entries(key) = elements
      index += 1

    val counters: Registry[(Sequence[Int], Int), Int]^ = Registry()

    rules.each: rule =>
      val baseKey: Sequence[Int] = Normalization.decompose(rule.base).to[Sequence]
      val targetKey: Sequence[Int] = Normalization.decompose(rule.target).to[Sequence]

      val baseElements: Sequence[Long] =
        entries.at(baseKey).or(panic(m"the tailoring base has no collation mapping"))

      val count = counters.at((baseKey, rule.level.ordinal)).or(0) + 1
      counters((baseKey, rule.level.ordinal)) = count
      if count > 0xff then panic(m"too many tailoring rules against one base")

      val first: Long =
        baseElements.at(Prim).or(panic(m"the tailoring base has no collation elements"))

      val bumped = rule.level match
        case CollationLevel.Primary =>
          CollationTable.pack
            ( primaryOf(first) + count, secondaryOf(first), tertiaryOf(first), false )

        case CollationLevel.Secondary =>
          CollationTable.pack
            ( primaryOf(first), secondaryOf(first) + count, tertiaryOf(first), false )

        case CollationLevel.Tertiary =>
          CollationTable.pack
            ( primaryOf(first), secondaryOf(first), tertiaryOf(first) + count, false )

      entries(targetKey) = bumped +: baseElements.skip(1)

    CollationTable.build
      ( Map.freeze(entries), implicitStarts, implicitEnds, implicitBases, implicitSubtrahends )
