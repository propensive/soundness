// P1 (neg): a body which never reaches a cancellation point cannot produce the brand, so "at
// least once" IS enforceable through the result type.
//LIB: p1-kernel.lib.scala
//EXPECT: Found: +\(sum : Int\)
//EXPECT: Required: kernel.Relented\[
import language.experimental.captureChecking
import language.experimental.separationChecking

import kernel.*

def total(): Int = branded:
  var sum = 0
  var i = 0
  while i < 1000 do
    sum += i
    i += 1
  sum
