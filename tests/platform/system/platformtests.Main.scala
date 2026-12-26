package platformtests

import anticipation.*
import murmuration.*

// Where a program is given its arguments, and gives its status back by exiting with it: an
// executable of Scala Native's, and the JVM's classes as Android runs them.
object Main:
  def main(arguments: scala.Array[String]): Unit =
    val words: List[Text] =
      List.from(scala.collection.immutable.ArraySeq.unsafeWrapArray(arguments)).map(_.tt)

    System.exit(Runner(words, List.from(Roster.suites)))
