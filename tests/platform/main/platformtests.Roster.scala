package platformtests

import probably.*

// The suites which are linked into the program.
object Roster:
  def suites: List[Suite[?]] = List(abacist.Tests)
