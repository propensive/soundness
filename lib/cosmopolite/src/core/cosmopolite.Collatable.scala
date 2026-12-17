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
package cosmopolite

import anticipation.*
import gossamer.*
import hieroglyph.*
import prepositional.*

object Collatable:
  // The sort order of a language, for the type which stands for it.
  def apply[language](collation: -> Collation): language is Collatable =
    val collation0: () -> Collation = () => collation

    new Collatable:
      type Self = language
      def collation: Collation = collation0()

  // The sort order of a language which has none of its own: the root collation's.
  def root[language]: language is Collatable = apply(collations.unicodeCollation)

  // The tailored sort orders, following CLDR.
  private[cosmopolite] lazy val polish: Collation = Collation:
    CollationTable.root.tailor:
      List
        ( CollationRule(t"a", t"ą", CollationLevel.Primary),
          CollationRule(t"ą", t"Ą", CollationLevel.Tertiary),
          CollationRule(t"c", t"ć", CollationLevel.Primary),
          CollationRule(t"ć", t"Ć", CollationLevel.Tertiary),
          CollationRule(t"e", t"ę", CollationLevel.Primary),
          CollationRule(t"ę", t"Ę", CollationLevel.Tertiary),
          CollationRule(t"l", t"ł", CollationLevel.Primary),
          CollationRule(t"ł", t"Ł", CollationLevel.Tertiary),
          CollationRule(t"n", t"ń", CollationLevel.Primary),
          CollationRule(t"ń", t"Ń", CollationLevel.Tertiary),
          CollationRule(t"o", t"ó", CollationLevel.Primary),
          CollationRule(t"ó", t"Ó", CollationLevel.Tertiary),
          CollationRule(t"s", t"ś", CollationLevel.Primary),
          CollationRule(t"ś", t"Ś", CollationLevel.Tertiary),
          CollationRule(t"z", t"ź", CollationLevel.Primary),
          CollationRule(t"ź", t"Ź", CollationLevel.Tertiary),
          CollationRule(t"ź", t"ż", CollationLevel.Primary),
          CollationRule(t"ż", t"Ż", CollationLevel.Tertiary) )

  private[cosmopolite] lazy val spanish: Collation = Collation:
    CollationTable.root.tailor:
      List
        ( CollationRule(t"n", t"ñ", CollationLevel.Primary),
          CollationRule(t"ñ", t"Ñ", CollationLevel.Tertiary) )

// The sort order of a language (its subject is the type which stands for the language): a
// language is made with it, and a `Locale` in scope confers its language's collation through
// the `localeCollation` given.
trait Collatable extends Typeclass.Pure:
  def collation: Collation
