# A locale, read from a language code

The user's language arrives as text, in a header or a setting. It is read with `as`, like a
number or a date, and the type which is asked for names the languages the program supports.

```scala fuel
compile
frame
  label A greeting in five languages
  code
      import languages.{de, en, es, fr, pl}

      val greeting: Polyglot[Text, en & pl & fr & de & es] =
        en("Hello") | pl("Cześć") | fr("Bonjour") | de("Hallo") | es("Hola")
frame
  label A locale, from a language code
  highlight as[Locale[en..es]]  the languages which the program supports
  code
      import languages.{de, en, es, fr, pl}

      val greeting: Polyglot[Text, en & pl & fr & de & es] =
        en("Hello") | pl("Cześć") | fr("Bonjour") | de("Hallo") | es("Hola")

      def welcome(code: Text): Text =
        given locale: Locale[en & pl & fr & de & es] =
          safely(code.as[Locale[en & pl & fr & de & es]]).or(Locale(en))

        greeting()
##
```

```scala fuel
run
##
import stdios.javaLangSystemStdio, termcapDefinitions.xterm256Termcap

Out.println(welcome("es-MX"))
Out.println(welcome("pl"))
Out.println(welcome("tlh"))
```

The last code is not one of the five, which is an error, and the program reads it as English.
[A locale from runtime data](../../soundness/modules/internationalization.md#a-locale-from-runtime-data)
describes the error.
