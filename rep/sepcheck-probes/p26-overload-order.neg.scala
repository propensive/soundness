// P26: a separation error which is reported or not by the order of the source files.
// Here the use is compiled ahead of the definitions, in the same run, and is rejected, as it
// should be. Compiled against the definitions' classes, it is rejected too.
//AFTER: p26-overload-order-defs.scala
//EXPECT: Separation failure
//EXPECT: overlap at +: \{terminal\}
import language.experimental.captureChecking
import language.experimental.separationChecking

// The form reads the terminal through `root` for as long as `run` holds the terminal's events,
// which only the terminal's exclusive holder may take.
def conduct(using terminal: Terminal^): Unit =
  val root = Board(terminal)
  Form(root).run(terminal.events())
