// P1 (pos): a body which ends in the branding cancellation point is accepted.
//LIB: p1-kernel.lib.scala
import language.experimental.captureChecking
import language.experimental.separationChecking

import kernel.*

def total(): Int = branded:
  var sum = 0
  var i = 0
  while i < 1000 do
    sum += i
    i += 1
  relenting(sum)
