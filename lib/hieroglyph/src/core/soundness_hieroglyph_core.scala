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
package soundness

export
  hieroglyph
  . { Bel, Bs, Bsl, Charset, Codepage, Chars, CollationRule, CollationTable, Cr,
      description, Dqt, enc, Encoding, Esc, Ff, GraphemeBreak, Ht, Lf, majuscule,
      Measurable,
      metrics, minuscule, Normalization, Nul, Sqt, subscript, superscript, TextSanitizer, ucs,
      Unicode, WideCharacterWidth, whitespace, control, designation, printable, unicode, letter,
      digit, alphanumeric, majuscular, minuscular, alphabetic, category, codepoint, defined,
      directionality, highSurrogate, ideographic, ignorable, javaIdentifierPart,
      javaIdentifierStart, lowSurrogate, mirrored, numeral, numeric, reversedBytes, separator,
      surrogate, surrogatePair, titlecase, titular, unicodeIdentifierPart,
      unicodeIdentifierStart }

package encodingSanitizers:
  export hieroglyph.encodingSanitizers.{strictEncodingSanitizer, substituteEncodingSanitizer}

package textSanitizers:
  export hieroglyph.textSanitizers.{skipSanitizer, strictSanitizer, substituteSanitizer,
      accrueSanitizer}

package textMetrics:
  export hieroglyph.textMetrics.{eastAsianScriptsMetric, wideCharacterWidthMetric, uniformMetric}

package charsets:
  export hieroglyph.charsets.{asciiCharset, iso88591Charset, utf16Charset, utf16BeCharset,
      utf16LeCharset, utf8Charset}

package codepages:
  export hieroglyph.codepages.{asciiCodepage, iso88591Codepage, utf16Codepage, utf16BeCodepage,
      utf16LeCodepage, utf8Codepage}

package communication:
  export hieroglyph.communication.unicodeCharNamesCommunicable
