package platformtests

import anticipation.*
import murmuration.*

object Main:
  def main(arguments: scala.Array[String]): Unit =
    val words: List[Text] =
      List.from(scala.collection.immutable.ArraySeq.unsafeWrapArray(arguments)).map(_.tt)

    System.exit(Runner(words, List.from(Roster.suites)))
