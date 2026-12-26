package platformtests

import anticipation.*
import murmuration.*

// Where a program is given its arguments, and gives its status back by exiting with it: an
// executable of Scala Native's, and the JVM's classes as Android runs them.
object Main:
  // Standard output by its descriptor, which is what a host reads the frames from; from then
  // on, whatever a test prints goes to standard error
  private def frames(): Data => Unit =
    val output: java.io.FileOutputStream = java.io.FileOutputStream(java.io.FileDescriptor.out)
    java.lang.System.setOut(java.lang.System.err)

    frame =>
      output.write(Array.unsafeJvm(frame))
      output.flush()

  def main(arguments: scala.Array[String]): Unit =
    val words: List[Text] =
      List.from(scala.collection.immutable.ArraySeq.unsafeWrapArray(arguments)).map(_.tt)

    val status: Int =
      if arguments.length > 0 && arguments(0) == "--frames"
      then scala.Console.withOut(java.lang.System.err.nn)(Runner(words, List.from(Roster.suites), frames))
      else Runner(words, List.from(Roster.suites), frames)

    System.exit(status)
