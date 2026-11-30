// P5 (neg): a loop in a task body which never mentions the worker is certainly uncancellable,
// and is reported where it stands.
//LIB: p5-macro.lib.scala
//EXPECT: this loop has no cancellation point
import inspected.*

def spin(): Int = async:
  var i = 0
  while i < 1000 do i += 1
  i
