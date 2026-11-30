// P4 (pos): the brand applied to a loop's step, not to the task's result. Every iteration
// must end in a cancellation point, which is the regularity the task-level brand lacks.
//LIB: p1-kernel.lib.scala
import language.experimental.captureChecking
import language.experimental.separationChecking

import kernel.*

def total(): Int = async:
  var sum = 0
  cooperate(1000): i =>
    sum += i
    relenting(())
  sum
