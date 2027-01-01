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

import soundness.*
import soundness.collationComparable
import soundness.localeCollation
import soundness.sortingAlgorithms.timsort

import languages.{de, en, es, fr, pl}

object Tests extends Suite("i18n", m"Cosmopolite tests"):
  def run(): Unit =
    suite(m"Language sort orders"):
      test(m"English uses dictionary order: cafe < café < caff"):
        given Locale[en] = Locale(en)
        proscenium.List("caff", "café", "cafe").sort
      . assert(_ == proscenium.List("cafe", "café", "caff"))

      test(m"Polish ó sorts as a letter between o and p"):
        given Locale[pl] = Locale(pl)
        proscenium.List("pod", "ó", "oz").sort
      . assert(_ == proscenium.List("oz", "ó", "pod"))

      test(m"Polish ż chains after ź after z"):
        given Locale[pl] = Locale(pl)
        proscenium.List("ż", "z", "ź").sort
      . assert(_ == proscenium.List("z", "ź", "ż"))

      test(m"Polish uppercase is a tertiary difference: ó < Ó"):
        given Locale[pl] = Locale(pl)
        "ó" < "Ó"
      . assert(_ == true)

      test(m"Spanish ñ sorts as a letter between n and o"):
        given Locale[es] = Locale(es)
        proscenium.List("año", "anzuelo", "ano").sort
      . assert(_ == proscenium.List("ano", "anzuelo", "año"))

      test(m"English keeps ñ with n: año < anzuelo"):
        given Locale[en] = Locale(en)
        proscenium.List("año", "anzuelo", "ano").sort
      . assert(_ == proscenium.List("ano", "año", "anzuelo"))

      test(m"German umlauts differ at the secondary level"):
        given Locale[de] = Locale(de)
        ("äb" > "ab", "äa" < "ab")
      . assert(_ == (true, true))

      // Forward secondary accents: modern CLDR French. The reversed relative order of coté
      // and côte under traditional (now Canadian) French would need backward secondaries.
      test(m"French uses forward secondary accents: coté < côte"):
        given Locale[fr] = Locale(fr)
        proscenium.List("côté", "coté", "côte", "cote").sort
      . assert(_ == proscenium.List("cote", "coté", "côte", "côté"))

    suite(m"Locale integration"):
      test(m"a locale of several languages sorts as the one it holds"):
        given Locale[pl & es] = Locale(pl)
        proscenium.List("pod", "ó", "oz").sort
      . assert(_ == proscenium.List("oz", "ó", "pod"))

      test(m"a via-typed value sees its language's collation"):
        // `minimum` rather than sorting and taking the first: the smallest element is what the
        // test is after, and it needs no algorithm — nor a proof that the list is non-empty.
        def first: Text via pl = proscenium.List("ó", "oz").minimum.or("")
        given Locale[pl] = Locale(pl)
        first
      . assert(_ == "oz")

    suite(m"Polyglot values"):
      test(m"a translation keeps every language whatever locale is in scope"):
        given Locale[en] = Locale(en)
        val greeting = en("Hello") | fr("Bonjour") | de("Hallo")
        greeting.values.size
      . assert(_ == 3)

      test(m"a translation is read in the language of the locale"):
        val greeting: Polyglot[Text, en & fr] = en("Hello") | fr("Bonjour")
        def welcome(using Locale[en & fr]): Text = greeting()
        (welcome(using Locale(en)), welcome(using Locale(fr)))
      . assert(_ == ("Hello", "Bonjour"))

      test(m"a locale for a language the translation lacks is rejected"):
        demilitarize:
          val greeting: Polyglot[Text, en & fr] = en("Hello") | fr("Bonjour")
          def welcome(using Locale[en & fr]): Text = greeting()
          welcome(using Locale(de))
      . assert(!_.nil)

      test(m"a locale is of the language it is made from"):
        demilitarize:
          val locale: Locale[en & fr] = Locale(de)
      . assert(!_.nil)

    suite(m"Decoding a locale"):
      test(m"a locale is decoded from its primary subtag, in any case"):
        import strategies.throwUnsafely
        proscenium.List("FR", "fr-CA", "de_AT", "pl", "en").map: code =>
          code.as[Locale[en & pl & fr & de & es]].language.code
      . assert(_ == proscenium.List("fr", "fr", "de", "pl", "en"))

      test(m"a locale is decoded as one of any set of languages"):
        import strategies.throwUnsafely
        "fr".as[Locale[en & fr]].language.name
      . assert(_ == "French")

      test(m"a locale is decoded as a single language"):
        import strategies.throwUnsafely
        "cy-GB".as[Locale[languages.cy]].language.name
      . assert(_ == "Welsh")

      test(m"the set of languages may be named by an alias"):
        import strategies.throwUnsafely
        type Supported = en & de
        "de".as[Locale[Supported]].language.code
      . assert(_ == "de")

      test(m"a language which is not supported is an error naming those which are"):
        val error = capture[Locale.Error]("it".as[Locale[en & fr]])
        (error.code, error.supported)
      . assert(_ == ("it", proscenium.List("en", "fr")))

      test(m"the error says which languages are supported"):
        capture[Locale.Error]("it".as[Locale[en & fr]]).message.text
      . assert(_ == "the language it is not one of the supported languages: en, fr")

      test(m"a language which no code names is an error"):
        capture[Locale.Error]("xx".as[Locale[en]]).code
      . assert(_ == "xx")

      test(m"a type which is not a language cannot be decoded as a locale"):
        demilitarize:
          import strategies.throwUnsafely
          "en".as[Locale[Text]]
        . map(_.message)
      . assert:
          _ == proscenium.List
                ( "the type String is not a language: no value of the same name beside it is a "
                  + "language whose Code is String" )

      test(m"decoding a locale needs somewhere to raise its error"):
        demilitarize:
          "en".as[Locale[en & fr]]
        . map(_.message.contains("contingency.Tactic[cosmopolite.Locale.Error]"))
      . assert(_ == proscenium.List(true))

    suite(m"The languages"):
      test(m"a language has its name in English"):
        (fr.name, pl.name, languages.cy.name, languages.nb.name)
      . assert(_ == ("French", "Polish", "Welsh", "Norwegian Bokmål"))

      test(m"a language whose code is a word elsewhere is imported under another name"):
        import languages.is as icelandic
        val greeting: Polyglot[Text, en & icelandic] = en("Hello") | icelandic("Halló")
        given Locale[en & icelandic] = Locale(icelandic)
        greeting()
      . assert(_ == "Halló")

      test(m"a language with no sort order of its own uses the root collation"):
        given Locale[languages.it] = Locale(languages.it)
        proscenium.List("caff", "café", "cafe").sort
      . assert(_ == proscenium.List("cafe", "café", "caff"))
