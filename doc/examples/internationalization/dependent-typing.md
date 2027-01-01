# A type which grows with each translation

Each language is a value which wraps a translation, and `|` joins two of them. The type of the
result is computed from its operands: it lists the languages which have been supplied so far.

```scala fuel
compile
frame
  label English
  code
      import languages.en

      val farewell: Polyglot[Text, en] = en("Farewell")
frame
  label And French
  highlight fr("Adieu")  adds fr to the type
  code
      import languages.{en, fr}

      val farewell: Polyglot[Text, en & fr] = en("Farewell") | fr("Adieu")
frame
  label And German
  highlight de("Lebewohl")  adds de to the type
  code
      import languages.{de, en, fr}

      val farewell: Polyglot[Text, en & fr & de] =
        en("Farewell") | fr("Adieu") | de("Lebewohl")
##
```

[Providing translations](../../soundness/modules/internationalization.md#providing-translations)
has the languages.
