// P3 (pos): a capture set is an upper bound. A parameter typed `() ->{worker} result` says the
// body MAY use the worker, and a body which never touches it conforms (`{} <: {worker}`), so
// no capture annotation can require that a cancellation point is reachable.
//LIB: p1-kernel.lib.scala
import language.experimental.captureChecking
import language.experimental.separationChecking

import kernel.*

def cancellable[result](using worker: Worker)(body: () ->{worker} result): result = body()

def pure(): Int = async:
  cancellable: () =>
    var i = 0
    while i < 1000 do i += 1
    i
