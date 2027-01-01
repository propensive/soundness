# A Kotlin method which may return null

Kotlin marks a result which may be `null` in its type, and a Kotlin compiler records that in the
classfile. A facade reads it: `Regex.find` returns a `MatchResult?`, so here it returns an
`Optional`, which cannot be used as though a match were certain.

```scala fuel
compile
frame
  label A match is taken for granted
  errors show
  code
      val number = make[kotlin.text.Regex]("[0-9]+")

      val act: Text = number.find("Act 3, Scene 1").value
frame
  label No match is given a meaning
  highlight let(_.value)  the facade over a MatchResult, where there is one
  highlight or("none")  what Kotlin's null becomes here
  code
      val number = make[kotlin.text.Regex]("[0-9]+")

      val act: Text = number.find("Act 3, Scene 1").let(_.value).or("none")
      val prologue: Text = number.find("Prologue").let(_.value).or("none")
##
```

```scala fuel
run
##
import stdios.javaLangSystemStdio, termcapDefinitions.xterm256Termcap

Out.println(act)
Out.println(prologue)
```

[Kotlin and Java facades](../../soundness/modules/foreign-interop.md#kotlin-and-java-facades)
describes what a facade reads, and [optionality](../../philosophy/optionality.md) the type
which stands for Kotlin's `?`.
