// The definitions P26 is about: a board which reads the terminal, with an overloaded `apply`,
// and a form which reads the board while it takes the terminal's events exclusively.
import language.experimental.captureChecking
import language.experimental.separationChecking
import caps.*

class Terminal extends ExclusiveCapability, Stateful:
  private var count = 0
  def columns: Int = count
  update def events(): Events^{this} = new Events

class Events extends Stateful:
  private var taken = 0
  update def next(): Int = { taken += 1; taken }

class Board(width: () ->{any.rd} Int)

object Board:
  def apply(terminal: Terminal): Board^{terminal.rd, any} = new Board(() => terminal.columns)

  // Without this second alternative the use is rejected whichever file comes first.
  def apply(width: Int): Board^ = new Board(() => width)

class Form(root: Board^) extends ExclusiveCapability, Stateful:
  private var last = 0
  update def run(events: Events^): Unit = last = events.next()

object Form:
  def apply(root: Board^): Form^{root, any} = new Form(root)
