// P25: a `Mutable` class which holds a frozen array (`Array[Byte]^{}`: its input, say) cannot
// pass one of its own exclusive arrays to a method which writes it. `this` is exclusive in an
// update method, and writing the field in place (`plane(0) = 1`) is accepted; the same class
// without the frozen field is accepted too (`p25-frozen-field-receiver.pos.scala`), as it is
// with the field typed as a bare, read-only `Array[Byte]`, as `AnyRef^{}`, or with the array
// inside another object. Only the frozen array field makes the receiver read-only for the
// purpose of the argument, whether it is a constructor parameter or a `val` in the body, and
// whether the callee is another object's method or the class's own update method. It is what
// hallucination's decoders met (#2909): they hold their `Data` and their scratch planes, and
// the transforms which fill the planes are separate methods. The expected error is the
// deficiency, not a rejection which is wanted.
//EXPECT: cannot subsume a read-only capture set of the stateful type Array\[Int\]\^\{Decoder\.this\}
import language.experimental.captureChecking
import language.experimental.separationChecking

object Filter:
  def write(plane: Array[Int]^, index: Int): Unit = plane(index) = 1

final class Decoder(input: Array[Byte]^{}) extends caps.Mutable:
  private var plane: Array[Int]^ = new Array[Int](4)

  update def inPlace(): Unit = plane(0) = 1
  update def lent(): Unit = Filter.write(plane, 0)
