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
        proscenium.List(t"caff", t"café", t"cafe").sort
      . assert(_ == proscenium.List(t"cafe", t"café", t"caff"))

      test(m"Polish ó sorts as a letter between o and p"):
        given Locale[pl] = Locale(pl)
        proscenium.List(t"pod", t"ó", t"oz").sort
      . assert(_ == proscenium.List(t"oz", t"ó", t"pod"))

      test(m"Polish ż chains after ź after z"):
        given Locale[pl] = Locale(pl)
        proscenium.List(t"ż", t"z", t"ź").sort
      . assert(_ == proscenium.List(t"z", t"ź", t"ż"))

      test(m"Polish uppercase is a tertiary difference: ó < Ó"):
        given Locale[pl] = Locale(pl)
        t"ó" < t"Ó"
      . assert(_ == true)

      test(m"Spanish ñ sorts as a letter between n and o"):
        given Locale[es] = Locale(es)
        proscenium.List(t"año", t"anzuelo", t"ano").sort
      . assert(_ == proscenium.List(t"ano", t"anzuelo", t"año"))

      test(m"English keeps ñ with n: año < anzuelo"):
        given Locale[en] = Locale(en)
        proscenium.List(t"año", t"anzuelo", t"ano").sort
      . assert(_ == proscenium.List(t"ano", t"año", t"anzuelo"))

      test(m"German umlauts differ at the secondary level"):
        given Locale[de] = Locale(de)
        (t"äb" > t"ab", t"äa" < t"ab")
      . assert(_ == (true, true))

      // Forward secondary accents: modern CLDR French. The reversed relative order of coté
      // and côte under traditional (now Canadian) French would need backward secondaries.
      test(m"French uses forward secondary accents: coté < côte"):
        given Locale[fr] = Locale(fr)
        proscenium.List(t"côté", t"coté", t"côte", t"cote").sort
      . assert(_ == proscenium.List(t"cote", t"coté", t"côte", t"côté"))

    suite(m"Locale integration"):
      test(m"a locale of several languages sorts as the one it holds"):
        given Locale[pl & es] = Locale(pl)
        proscenium.List(t"pod", t"ó", t"oz").sort
      . assert(_ == proscenium.List(t"oz", t"ó", t"pod"))

      test(m"a via-typed value sees its language's collation"):
        // `minimum` rather than sorting and taking the first: the smallest element is what the
        // test is after, and it needs no algorithm — nor a proof that the list is non-empty.
        def first: Text via pl = proscenium.List(t"ó", t"oz").minimum.or(t"")
        given Locale[pl] = Locale(pl)
        first
      . assert(_ == t"oz")

    suite(m"Polyglot values"):
      test(m"a translation keeps every language whatever locale is in scope"):
        given Locale[en] = Locale(en)
        val greeting = en(t"Hello") | fr(t"Bonjour") | de(t"Hallo")
        greeting.values.size
      . assert(_ == 3)

      test(m"a translation is read in the language of the locale"):
        val greeting: Polyglot[Text, en & fr] = en(t"Hello") | fr(t"Bonjour")
        def welcome(using Locale[en & fr]): Text = greeting()
        (welcome(using Locale(en)), welcome(using Locale(fr)))
      . assert(_ == (t"Hello", t"Bonjour"))

      test(m"a locale for a language the translation lacks is rejected"):
        demilitarize:
          val greeting: Polyglot[Text, en & fr] = en(t"Hello") | fr(t"Bonjour")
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
        proscenium.List(t"FR", t"fr-CA", t"de_AT", t"pl", t"en").map: code =>
          code.as[Locale[en & pl & fr & de & es]].language.code
      . assert(_ == proscenium.List(t"fr", t"fr", t"de", t"pl", t"en"))

      test(m"a locale is decoded as one of any set of languages"):
        import strategies.throwUnsafely
        t"fr".as[Locale[en & fr]].language.name
      . assert(_ == t"French")

      test(m"a locale is decoded as a single language"):
        import strategies.throwUnsafely
        t"cy-GB".as[Locale[languages.cy]].language.name
      . assert(_ == t"Welsh")

      test(m"the set of languages may be named by an alias"):
        import strategies.throwUnsafely
        type Supported = en & de
        t"de".as[Locale[Supported]].language.code
      . assert(_ == t"de")

      test(m"a language which is not supported is an error naming those which are"):
        val error = capture[Locale.Error](t"it".as[Locale[en & fr]])
        (error.code, error.supported)
      . assert(_ == (t"it", proscenium.List(t"en", t"fr")))

      test(m"the error says which languages are supported"):
        capture[Locale.Error](t"it".as[Locale[en & fr]]).message.text
      . assert(_ == t"the language it is not one of the supported languages: en, fr")

      test(m"a language which no code names is an error"):
        capture[Locale.Error](t"xx".as[Locale[en]]).code
      . assert(_ == t"xx")

      test(m"a type which is not a language cannot be decoded as a locale"):
        demilitarize:
          import strategies.throwUnsafely
          t"en".as[Locale[Text]]
        . map(_.message)
      . assert:
          _ == proscenium.List
                ( t"the type Text is not a language: no value of the same name beside it is a "
                  + t"language whose Code is Text" )

      test(m"decoding a locale needs somewhere to raise its error"):
        demilitarize:
          t"en".as[Locale[en & fr]]
        . map(_.message.tt.contains(t"contingency.Tactic[cosmopolite.Locale.Error]"))
      . assert(_ == proscenium.List(true))

    suite(m"The languages"):
      test(m"a language has its name in English"):
        (fr.name, pl.name, languages.cy.name, languages.nb.name)
      . assert(_ == (t"French", t"Polish", t"Welsh", t"Norwegian Bokmål"))

      test(m"a language whose code is a word elsewhere is imported under another name"):
        import languages.is as icelandic
        val greeting: Polyglot[Text, en & icelandic] = en(t"Hello") | icelandic(t"Halló")
        given Locale[en & icelandic] = Locale(icelandic)
        greeting()
      . assert(_ == t"Halló")

      test(m"a language with no sort order of its own uses the root collation"):
        given Locale[languages.it] = Locale(languages.it)
        proscenium.List(t"caff", t"café", t"cafe").sort
      . assert(_ == proscenium.List(t"cafe", t"café", t"caff"))
