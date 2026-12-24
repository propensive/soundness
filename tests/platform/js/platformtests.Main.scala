package platformtests

import scala.scalajs.js

import anticipation.*
import murmuration.*

// Scala.js gives `main` no arguments and has no `System.exit`: under Node, both are the
// `process` object's, whose `exitCode` is the status the program ends with once it has no more
// to do.
object Main:
  def main(ignored: scala.Array[String]): Unit =
    val process: js.Dynamic = js.Dynamic.global.process
    val words: js.Array[String] = scala.Universal.cast[js.Array[String]](process.argv)
    val arguments: List[Text] = List.from(words.toSeq.drop(2)).map(_.tt)
    process.exitCode = Runner(arguments, List.from(Roster.suites))
