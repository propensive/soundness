// P3 (neg): the bound does work downwards. A body typed pure cannot contain a cancellation
// point, because every one needs the `Worker`; so "this task cannot be cancelled" is a
// property the checker can certify, where "this task can be" is not.
//LIB: p1-kernel.lib.scala
//EXPECT: cannot flow into capture set
import language.experimental.captureChecking
import language.experimental.separationChecking

import kernel.*

def uncancellable[result](body: () -> result): result = body()

def relents(): Int = async:
  uncancellable: () =>
    relent()
    42
