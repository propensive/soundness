// P5 (pos): loops which reach a cancellation point, directly or through a helper which takes
// the worker, are accepted; so is a body with no loop at all.
//LIB: p5-macro.lib.scala
import inspected.*

def direct(): Int = async:
  var i = 0
  while i < 1000 do
    relent()
    i += 1
  i

def indirect(): Int = async:
  var i = 0
  while i < 1000 do i = helper(i)
  i

def brief(): Int = async(1 + 1)
