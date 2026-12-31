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

import scala.caps
import scala.language.experimental.pureFunctions

import anticipation.*
import contingency.*
import fulminate.*
import vacuous.*

// The members of `java.lang.Character` which take a `Char`, as extensions on it. Predicates are
// named as adjectives rather than with the JVM's `is` prefix. `majuscular`/`minuscular` are the
// predicates corresponding to the `majuscule`/`minuscule` conversions below; they are
// deliberately NOT called `upper`/`lower`, which are gossamer's `Text` case conversions and
// would collide in the `soundness` umbrella. A value the JVM marks with a negative sentinel is
// `Unset` here.
extension (char: Char)
  inline def whitespace: Boolean = java.lang.Character.isWhitespace(char)
  inline def control: Boolean = java.lang.Character.isISOControl(char)
  inline def printable: Boolean = !char.control && !char.whitespace
  def designation: Optional[Text] = Unicode.name(char)

  // The Unicode general category, and the predicates over it
  inline def category: Unicode.Category = Unicode.Category(char)
  inline def letter: Boolean = java.lang.Character.isLetter(char)
  inline def digit: Boolean = java.lang.Character.isDigit(char)
  inline def alphanumeric: Boolean = java.lang.Character.isLetterOrDigit(char)
  inline def alphabetic: Boolean = java.lang.Character.isAlphabetic(char)
  inline def ideographic: Boolean = java.lang.Character.isIdeographic(char)
  inline def majuscular: Boolean = java.lang.Character.isUpperCase(char)
  inline def minuscular: Boolean = java.lang.Character.isLowerCase(char)
  inline def titular: Boolean = java.lang.Character.isTitleCase(char)
  inline def separator: Boolean = java.lang.Character.isSpaceChar(char)
  inline def defined: Boolean = java.lang.Character.isDefined(char)
  inline def mirrored: Boolean = java.lang.Character.isMirrored(char)
  inline def directionality: Byte = java.lang.Character.getDirectionality(char)

  // Whether the character may begin or continue an identifier, by Java's rules or by Unicode's,
  // and whether it is ignored within one
  inline def javaIdentifierStart: Boolean = java.lang.Character.isJavaIdentifierStart(char)
  inline def javaIdentifierPart: Boolean = java.lang.Character.isJavaIdentifierPart(char)
  inline def unicodeIdentifierStart: Boolean = java.lang.Character.isUnicodeIdentifierStart(char)
  inline def unicodeIdentifierPart: Boolean = java.lang.Character.isUnicodeIdentifierPart(char)
  inline def ignorable: Boolean = java.lang.Character.isIdentifierIgnorable(char)

  // The value of the character as a digit in `radix`, and its numeric value in Unicode (`Ⅻ` is
  // 12); `Unset` where it has none, or, for `numeric`, where that value is not a whole number
  inline def numeral(radix: Int): Optional[Int] =
    java.lang.Character.digit(char, radix).unless(_ < 0)

  inline def numeric: Optional[Int] = java.lang.Character.getNumericValue(char).unless(_ < 0)

  // UTF-16 surrogates: a high surrogate followed by a low one encodes a codepoint beyond the
  // Basic Multilingual Plane
  inline def surrogate: Boolean = java.lang.Character.isSurrogate(char)
  inline def highSurrogate: Boolean = java.lang.Character.isHighSurrogate(char)
  inline def lowSurrogate: Boolean = java.lang.Character.isLowSurrogate(char)
  inline def surrogatePair(low: Char): Boolean = java.lang.Character.isSurrogatePair(char, low)
  inline def codepoint(low: Char): Int = java.lang.Character.toCodePoint(char, low)

  inline def reversedBytes: Char = java.lang.Character.reverseBytes(char)

package charsets:
  given utf8Charset: (sanitizer: TextSanitizer) => (Charset) =
    Charset(Encoding.Utf8)

  given utf16Charset: (sanitizer: TextSanitizer) => (Charset) =
    Charset(Encoding.codec("UTF-16".tt))

  given utf16LeCharset: (sanitizer: TextSanitizer) => (Charset) =
    Charset(Encoding.codec("UTF-16LE".tt))

  given utf16BeCharset: (sanitizer: TextSanitizer) => (Charset) =
    Charset(Encoding.codec("UTF-16BE".tt))

  given asciiCharset: (sanitizer: TextSanitizer) => (Charset) =
    Charset(Encoding.Ascii)

  given iso88591Charset: (sanitizer: TextSanitizer) => (Charset) =
    Charset(Encoding.Latin1)

package codepages:
  // One instance of each under the default sanitizer, which `sanitized` returns unchanged, so
  // the usual case allocates nothing when a codepage is summoned. Each is lazy, so that a program
  // links the encodings it names, and not all of these for the sake of one (#2815).
  private lazy val utf8: Codepage = Codepage(Encoding.Utf8)
  private lazy val utf16: Codepage = Codepage(Encoding.codec("UTF-16".tt))
  private lazy val utf16Le: Codepage = Codepage(Encoding.codec("UTF-16LE".tt))
  private lazy val utf16Be: Codepage = Codepage(Encoding.codec("UTF-16BE".tt))
  private lazy val ascii: Codepage = Codepage(Encoding.Ascii)
  private lazy val iso88591: Codepage = Codepage(Encoding.Latin1)

  given utf8Codepage: (sanitizer: Encoding.Sanitizer) => Codepage = utf8.sanitized(sanitizer)
  given utf16Codepage: (sanitizer: Encoding.Sanitizer) => Codepage = utf16.sanitized(sanitizer)

  given utf16LeCodepage: (sanitizer: Encoding.Sanitizer) => Codepage =
    utf16Le.sanitized(sanitizer)

  given utf16BeCodepage: (sanitizer: Encoding.Sanitizer) => Codepage =
    utf16Be.sanitized(sanitizer)

  given asciiCodepage: (sanitizer: Encoding.Sanitizer) => Codepage = ascii.sanitized(sanitizer)

  given iso88591Codepage: (sanitizer: Encoding.Sanitizer) => Codepage =
    iso88591.sanitized(sanitizer)

package encodingSanitizers:
  // Sealed like `textSanitizers.strictSanitizer` below: the resolution-scoped tactic shares the
  // sanitizer's given-resolution lifetime, keeping `Codepage` untracked.
  given strictEncodingSanitizer: (Tactic[Codepage.Error]^) => (Encoding.Sanitizer) =
    // [sealed-capture:3] given sanitizer over resolution-scoped tactic (#2892)
    caps.unsafe.unsafeAssumePure: (char, encoding) => abort(Codepage.Error(char, encoding))

  // The default, named so that it can be chosen again inside a scope which imports the strict one.
  given substituteEncodingSanitizer: Encoding.Sanitizer = Encoding.Sanitizer.substitute

package textSanitizers:
  // Sealed per the codec-thunk pattern (rep/DECISIONS.md): the resolution-scoped tactic
  // shares the sanitizer's given-resolution lifetime, keeping `Charset` untracked.
  given strictSanitizer: (Tactic[Charset.Error]^) => (TextSanitizer) =
    // [sealed-capture:3] given sanitizer over resolution-scoped tactic (#2892)
    caps.unsafe.unsafeAssumePure: (position, encoding) => abort(Charset.Error(position, encoding))

  given skipSanitizer: TextSanitizer = (position, encoding) => Unset
  given substituteSanitizer: TextSanitizer = (position, encoding) => '?'

  // Sealed like `strictSanitizer` above.
  given accrueSanitizer
  :   (Tactic[Charset.Error]^, Foci[Charset.Focus]) => (TextSanitizer) =

    // [sealed-capture:3] given sanitizer over resolution-scoped tactic and foci (#2892)
    caps.unsafe.unsafeAssumePure: (position, encoding) =>
      focus(Charset.Focus(position)):
        raise(Charset.Error(position, encoding))

      '?'

package communication:
  given unicodeCharNamesCommunicable: Char is Communicable = char => Message:
    val name =
      char.designation.let { text => Unicode.smallCaps(text.s.toLowerCase.nn.tt) }.or("unknown".tt)

    if char.printable then s"$name [$char]".tt else name

extension (inline context: StringContext)
  transparent inline def enc(): Encoding = ${hieroglyph.internal.encoding('context)}
  transparent inline def ucs(): Char | Text = ${hieroglyph.internal.char('context)}

package textMetrics:
  given uniformMetric: Char is Measurable = _ => 1
  given eastAsianScriptsMetric: Char is Measurable = Unicode.eastAsianWidth(_).let(_.width).or(1)

  given wideCharacterWidthMetric: Char is Measurable =
    char => WideCharacterWidth.width(char.toInt).max(0)

extension (char: Char)
  def superscript: Optional[Char] = Chars.superscript.applyOrElse(char, _ => Unset)
  def subscript: Optional[Char] = Chars.subscript.applyOrElse(char, _ => Unset)
  def description: Optional[Text] = Unicode.name(char)
  inline def minuscule: Char = java.lang.Character.toLowerCase(char)
  inline def majuscule: Char = java.lang.Character.toUpperCase(char)
  inline def titlecase: Char = java.lang.Character.toTitleCase(char)

extension (int: Int)
  def unicode: Text = String(java.lang.Character.toChars(int)).tt

extension [measurable: Measurable](element: measurable) def metrics: Int = measurable.width(element)

final val Nul: '\u0000' = '\u0000'
final val Bel: '\u0007' = '\u0007'
final val Ht: '\u0009' = '\u0009'
final val Lf: '\u000a' = '\u000a'
final val Ff: '\u000c' = '\u000c'
final val Cr: '\u000d' = '\u000d'
final val Esc: '\u001b' = '\u001b'
final val Sqt: '\'' = '\''
final val Dqt: '"' = '"'
final val Bsl: '\\' = '\\'
final val Bs: '\u0008' = '\u0008'
