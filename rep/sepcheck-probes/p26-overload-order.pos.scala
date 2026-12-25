// P26, the fault: the same use, with the definitions' file given to the compiler first, is
// ACCEPTED. It needs the overloaded `Board.apply`; with one alternative the use is rejected
// in either order. This file passing is the bug: when it starts to fail, the compiler has
// been repaired, and it becomes a second `.neg`.
//BEFORE: p26-overload-order-defs.scala
import language.experimental.captureChecking
import language.experimental.separationChecking

// The form reads the terminal through `root` for as long as `run` holds the terminal's events,
// which only the terminal's exclusive holder may take.
def conduct(using terminal: Terminal^): Unit =
  val root = Board(terminal)
  Form(root).run(terminal.events())
