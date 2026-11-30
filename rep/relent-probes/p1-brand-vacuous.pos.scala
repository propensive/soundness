// P1 (pos, and the point of it): the brand is satisfied by ONE cancellation point after a loop
// which never relents. The loop below cannot be cancelled while it runs, and the single check
// at its end only discards a result which a cancelled task's result already is. "At least
// once" is enforceable and worth nothing.
//LIB: p1-kernel.lib.scala
import language.experimental.captureChecking
import language.experimental.separationChecking

import kernel.*

def spin(): Long = branded:
  var i = 0L
  while i < Long.MaxValue do i += 1
  relenting(i)
