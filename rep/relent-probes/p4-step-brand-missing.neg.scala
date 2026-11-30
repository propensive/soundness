// P4 (neg): a step which does not relent is rejected. The guarantee is per iteration of THIS
// loop only: a raw `while` beside it, or a long step, is not seen.
//LIB: p1-kernel.lib.scala
//EXPECT: Required: kernel.Relented\[Unit\]
import language.experimental.captureChecking
import language.experimental.separationChecking

import kernel.*

def total(): Int = async:
  var sum = 0
  cooperate(1000): i =>
    sum += i
  sum
