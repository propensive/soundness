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

import scala.collection.immutable.TreeMap
import scala.math.Ordering

import anticipation.*
import denominative.*
import distillate.*
import fulminate.*
import kaleidoscope.*
import rudiments.*
import vacuous.*

object Unicode:
  import hieroglyph.internal.*

  // The general category of a character, with the abbreviation Unicode gives it (`Lu`, `Pd`)
  object Category:
    def apply(char: Char): Category = java.lang.Character.getType(char) match
      case java.lang.Character.UPPERCASE_LETTER           => UppercaseLetter
      case java.lang.Character.LOWERCASE_LETTER           => LowercaseLetter
      case java.lang.Character.TITLECASE_LETTER           => TitlecaseLetter
      case java.lang.Character.MODIFIER_LETTER            => ModifierLetter
      case java.lang.Character.OTHER_LETTER               => OtherLetter
      case java.lang.Character.NON_SPACING_MARK           => NonspacingMark
      case java.lang.Character.COMBINING_SPACING_MARK     => SpacingMark
      case java.lang.Character.ENCLOSING_MARK             => EnclosingMark
      case java.lang.Character.DECIMAL_DIGIT_NUMBER       => DecimalNumber
      case java.lang.Character.LETTER_NUMBER              => LetterNumber
      case java.lang.Character.OTHER_NUMBER               => OtherNumber
      case java.lang.Character.CONNECTOR_PUNCTUATION      => ConnectorPunctuation
      case java.lang.Character.DASH_PUNCTUATION           => DashPunctuation
      case java.lang.Character.START_PUNCTUATION          => OpenPunctuation
      case java.lang.Character.END_PUNCTUATION            => ClosePunctuation
      case java.lang.Character.INITIAL_QUOTE_PUNCTUATION  => InitialPunctuation
      case java.lang.Character.FINAL_QUOTE_PUNCTUATION    => FinalPunctuation
      case java.lang.Character.OTHER_PUNCTUATION          => OtherPunctuation
      case java.lang.Character.MATH_SYMBOL                => MathSymbol
      case java.lang.Character.CURRENCY_SYMBOL            => CurrencySymbol
      case java.lang.Character.MODIFIER_SYMBOL            => ModifierSymbol
      case java.lang.Character.OTHER_SYMBOL               => OtherSymbol
      case java.lang.Character.SPACE_SEPARATOR            => SpaceSeparator
      case java.lang.Character.LINE_SEPARATOR             => LineSeparator
      case java.lang.Character.PARAGRAPH_SEPARATOR        => ParagraphSeparator
      case java.lang.Character.CONTROL                    => Control
      case java.lang.Character.FORMAT                     => Format
      case java.lang.Character.SURROGATE                  => Surrogate
      case java.lang.Character.PRIVATE_USE                => PrivateUse
      case _                                              => Unassigned

  enum Category(val abbreviation: Text) derives Discernible:
    case Unassigned           extends Category("Cn".tt)
    case UppercaseLetter      extends Category("Lu".tt)
    case LowercaseLetter      extends Category("Ll".tt)
    case TitlecaseLetter      extends Category("Lt".tt)
    case ModifierLetter       extends Category("Lm".tt)
    case OtherLetter          extends Category("Lo".tt)
    case NonspacingMark       extends Category("Mn".tt)
    case SpacingMark          extends Category("Mc".tt)
    case EnclosingMark        extends Category("Me".tt)
    case DecimalNumber        extends Category("Nd".tt)
    case LetterNumber         extends Category("Nl".tt)
    case OtherNumber          extends Category("No".tt)
    case ConnectorPunctuation extends Category("Pc".tt)
    case DashPunctuation      extends Category("Pd".tt)
    case OpenPunctuation      extends Category("Ps".tt)
    case ClosePunctuation     extends Category("Pe".tt)
    case InitialPunctuation   extends Category("Pi".tt)
    case FinalPunctuation     extends Category("Pf".tt)
    case OtherPunctuation     extends Category("Po".tt)
    case MathSymbol           extends Category("Sm".tt)
    case CurrencySymbol       extends Category("Sc".tt)
    case ModifierSymbol       extends Category("Sk".tt)
    case OtherSymbol          extends Category("So".tt)
    case SpaceSeparator       extends Category("Zs".tt)
    case LineSeparator        extends Category("Zl".tt)
    case ParagraphSeparator   extends Category("Zp".tt)
    case Control              extends Category("Cc".tt)
    case Format               extends Category("Cf".tt)
    case Surrogate            extends Category("Cs".tt)
    case PrivateUse           extends Category("Co".tt)

    // The cases are grouped by the first letter of their abbreviations, so each major class is
    // a range of ordinals.
    def letter: Boolean = ordinal >= 1 && ordinal <= 5
    def mark: Boolean = ordinal >= 6 && ordinal <= 8
    def number: Boolean = ordinal >= 9 && ordinal <= 11
    def punctuation: Boolean = ordinal >= 12 && ordinal <= 18
    def symbol: Boolean = ordinal >= 19 && ordinal <= 22
    def separator: Boolean = ordinal >= 23 && ordinal <= 25
    def other: Boolean = ordinal == 0 || ordinal >= 26

  private object Hex:
    def unapply(text: Text): Option[Int] =
      Numerals.int(text, 16)(Unset).option

  private val smallCapsAlphabet: String = "ᴀʙᴄᴅᴇꜰɢʜɪᴊᴋʟᴍɴᴏᴘǫʀsᴛᴜᴠᴡxʏᴢ"

  def smallCaps(text: Text): Text =
    text.s.map:
      case char if char >= 'a' && char <= 'z' => smallCapsAlphabet.charAt(char - 'a')
      case char                               => char

    . tt

  object EaWidth:
    def unapply(code: Text): Option[EaWidth] =
      // Explicit match rather than `only {…}.option`: `only` takes a partial function,
      // which is capture-tracked under capture checking.
      code.s match
        case "N"  => Some(Neutral)
        case "W"  => Some(Wide)
        case "A"  => Some(Ambiguous)
        case "H"  => Some(HalfWidth)
        case "F"  => Some(FullWidth)
        case "Na" => Some(Narrow)
        case _    => None

  enum EaWidth derives Discernible:
    case Neutral, Narrow, Wide, Ambiguous, FullWidth, HalfWidth

    def width: Int = this match
      case Wide | FullWidth => 2
      case _                => 1

  def eastAsianWidth(char: Char): Optional[EaWidth] = eastAsianWidth(char.toInt)

  def eastAsianWidth(codepoint: Int): Optional[EaWidth] =
    // Each entry's packed key is `(from << 32) + to`, so entries sort by `from` first. Searching
    // with `(codepoint + 1) << 32` and `maxBefore` (strict <) returns the entry with the largest
    // `from` ≤ `codepoint`; the membership test then confirms `codepoint` falls inside `to`.
    val searchKey: CharRange = CharRange(codepoint + 1, 0)

    eastAsianWidths.maxBefore(searchKey).match
      case Some((range, ea)) if codepoint >= range.from && codepoint <= range.to => ea
      case _                                                                     => Unset

  def visible(char: Char): Char = char match
    case '\u007f'            => '␥'
    case ' '                 => '␣'
    case char if char <= ' ' => ('\u2400' + char).toChar
    case char                => char

  def apply(name: Text): Optional[Char | Text] = unicodeData(name)
  def name(char: Char): Optional[Text] = unicodeNames(char)

  lazy val unicodeData: Map[Text, Char | Text] =
    val in: ji.InputStream =
      Optional(runtimeClass(this).getResourceAsStream("/hieroglyph/UnicodeData.txt"))
      . or(remoteUnicodeData("UNIDATA/UnicodeData.txt".tt))
      . or(panic(m"could not find hieroglyph/UnicodeData.txt on the classpath"))

    val entries =
      Iterator.from(scala.io.Source.fromInputStream(in).getLines())
      . map(_.split(";").nn.iterator.to(List))
      . sweep:
          case hex :: name :: _ if !name.nn.startsWith("<") =>
            val hexInt = Integer.parseInt(hex, 16)

            val value: Char | Text =
              if hexInt < 65536 then hexInt.toChar
              else new String(java.lang.Character.toChars(hexInt)).tt

            (name.nn.tt, value)

    Map.build[Text, Char | Text]: names =>
      entries.each: entry => names(entry(0)) = entry(1)

  lazy val unicodeNames: Map[Char | Text, Text] =
    unicodeData.remap: (key, value) =>
      value -> key.s.split(" ").nn.iterator.map(_.nn.toLowerCase.nn.capitalize).mkString(" ").tt

  lazy val eastAsianWidths: TreeMap[CharRange, EaWidth] =
    // A `TreeMap` orders its keys with a stdlib `Ordering`, so the `Comparable` is adapted here
    // rather than being one; the two agree by construction.
    given ordering: Ordering[CharRange] = CharRange.comparable.ordering

    extension (map: TreeMap[CharRange, EaWidth])
      def append(range: CharRange, width: EaWidth): TreeMap[CharRange, EaWidth] =
        if map.isEmpty then map.updated(range, width)
        else if map.lastKey.to == (range.from - 1) && map(map.lastKey) == width
        then map.removed(map.lastKey).updated(CharRange(map.lastKey.from, range.to), width)
        else map.updated(range, width)

    @tailrec
    def recur(stream: Chain[Text], map: TreeMap[CharRange, EaWidth])
    :   TreeMap[CharRange, EaWidth] =

      stream match
        case
          r"${Hex(from)}([0-9A-F]{4,6})\.\.${Hex(to)}([0-9A-F]{4,6});${EaWidth(w)}([AFHNW]a?).*" #::
            tail =>
          recur(tail, map.append(CharRange(from, to), w))

        case r"${Hex(from)}([0-9A-F]{4,6});${EaWidth(w)}([AFHNW]a?).*" #:: tail =>
          recur(tail, map.append(CharRange(from, from), w))

        case head #:: tail =>
          recur(tail, map)

        case _ =>
          map

    val in: ji.InputStream =
      Optional(runtimeClass(this).getResourceAsStream("/hieroglyph/EastAsianWidth.txt"))
      . or(remoteUnicodeData("UNIDATA/EastAsianWidth.txt".tt))
      . or(panic(m"could not find hieroglyph/EastAsianWidth.txt on the classpath"))

    val stream = scala.io.Source.fromInputStream(in).getLines().map(Text(_)).to(Chain)

    recur(stream, TreeMap())
