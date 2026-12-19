package nativemain

import anticipation.*

// A `Suite` has no `main`: fume drives suites through `Suite#invoke` and renders their event
// stream, but fume runs JVM classpaths only, so a native binary needs an entry point of its own.
// This one invokes the suite with the command-line selection terms, discards the events, and
// exits with the suite's status (0 passed, 1 failures, 2 threw), which is all that is checked.
//
// It is the same for every suite. Which suite it runs is said beside it, in a source of one
// line (`tests/native/<library>/suite.scala`), since a native binary cannot find a class by
// its name.
object NativeMain:
  def main(arguments: scala.Array[String]): Unit =
    val builder = java.lang.StringBuilder()
    var index = 0

    while index < arguments.length do
      if index > 0 then builder.append('\n')
      builder.append(arguments(index))
      index += 1

    val terms: String = new String(builder)
    val status: Int = suite.invoke(terms.tt, { (event: probably.TestEvent) => () })
    java.lang.System.exit(status)
