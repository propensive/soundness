package platformtests

import scala.scalajs.js

import anticipation.*
import murmuration.*

// Scala.js gives `main` no arguments and has no `System.exit`: under Node, both are the
// `process` object's, whose `exitCode` is the status the program ends with once it has no more
// to do.
object Main:
  // Node's own standard output is written when the program next yields, and a suite does not
  // yield until it has finished: a host would see nothing of a run until it was over. The
  // descriptor is written directly, so that a frame has left the process before the next
  // test begins. A pipe which is full says so (`EAGAIN`) and is tried again, and a write
  // which takes part of a frame is followed by one for the rest.
  private def frames(): Data => Unit =
    val filesystem: js.Dynamic = js.Dynamic.global.require("fs")
    java.lang.System.setOut(java.lang.System.err)

    frame =>
      val bytes: js.typedarray.Int8Array = js.typedarray.byteArray2Int8Array(Array.unsafeJvm(frame))
      val view: js.typedarray.Uint8Array = new js.typedarray.Uint8Array(bytes.buffer, bytes.byteOffset, bytes.length)
      var written: Int = 0

      while written < view.length do
        try written += scala.Universal.cast[Int](filesystem.writeSync(1, view, written, view.length - written))
        catch case error: js.JavaScriptException =>
          val code: Any = scala.Universal.cast[js.Dynamic](error.exception).code
          if !Universal.equal(code, "EAGAIN") then throw error

  def main(ignored: scala.Array[String]): Unit =
    val process: js.Dynamic = js.Dynamic.global.process
    val words: js.Array[String] = scala.Universal.cast[js.Array[String]](process.argv)
    val arguments: List[Text] = List.from(words.toSeq.drop(2)).map(_.tt)

    process.exitCode =
      if words.length > 2 && words(2) == "--frames"
      then scala.Console.withOut(java.lang.System.err.nn)(Runner(arguments, List.from(Roster.suites), frames))
      else Runner(arguments, List.from(Roster.suites), frames)
