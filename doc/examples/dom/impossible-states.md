# A method the browser does not have

A script for a page is written by navigating `document` as though the DOM's interfaces were
Scala types. They are checked against the browser's own definitions, so a misspelled method is a
compile error and not `undefined is not a function` in somebody's browser. An element which
may not be found has no members until the script says what is done without it.

```scala fuel
compile
frame
  label An `l` where an `I` belongs
  errors show
  code
      val heading = document.getElementByld(t"heading")
frame
  label A method which `Document` declares
  highlight getElementById  from the DOM's own interface definition
  code
      val heading = document.getElementById(t"heading")
frame
  label And one which its result declares, if an element is found
  highlight remove()  a member of `Element`
  code
      val heading = document.getElementById(t"heading")
      val cleared = heading.let((found: Foreign of "Element" from Browser) => found.remove())
##
```

```scala fuel
run
##
import stdios.javaLangSystemStdio, termcapDefinitions.xterm256Termcap

Out.println(Javascript.serialize(cleared.expr))
```

[Navigating the DOM](../../soundness/modules/dom.md#navigating-the-dom) describes how each step
gives a value of the declared type.
