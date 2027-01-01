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
        ( CollationRule("a", "ą", CollationLevel.Primary),
          CollationRule("ą", "Ą", CollationLevel.Tertiary),
          CollationRule("c", "ć", CollationLevel.Primary),
          CollationRule("ć", "Ć", CollationLevel.Tertiary),
          CollationRule("e", "ę", CollationLevel.Primary),
          CollationRule("ę", "Ę", CollationLevel.Tertiary),
          CollationRule("l", "ł", CollationLevel.Primary),
          CollationRule("ł", "Ł", CollationLevel.Tertiary),
          CollationRule("n", "ń", CollationLevel.Primary),
          CollationRule("ń", "Ń", CollationLevel.Tertiary),
          CollationRule("o", "ó", CollationLevel.Primary),
          CollationRule("ó", "Ó", CollationLevel.Tertiary),
          CollationRule("s", "ś", CollationLevel.Primary),
          CollationRule("ś", "Ś", CollationLevel.Tertiary),
          CollationRule("z", "ź", CollationLevel.Primary),
          CollationRule("ź", "Ź", CollationLevel.Tertiary),
          CollationRule("ź", "ż", CollationLevel.Primary),
          CollationRule("ż", "Ż", CollationLevel.Tertiary) )

  private[cosmopolite] lazy val spanish: Collation = Collation:
    CollationTable.root.tailor:
      List
        ( CollationRule("n", "ñ", CollationLevel.Primary),
          CollationRule("ñ", "Ñ", CollationLevel.Tertiary) )

// The sort order of a language (its subject is the type which stands for the language): a
// language is made with it, and a `Locale` in scope confers its language's collation through
// the `localeCollation` given.
trait Collatable extends Typeclass.Pure:
  def collation: Collation
