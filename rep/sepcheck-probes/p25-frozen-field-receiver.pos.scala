// P25, the controls: the shapes around `p25-frozen-field-receiver.neg.scala` which are
// accepted. A `Mutable` class lends its own exclusive array to a method which writes it when
// it holds no frozen array (`Plain`), when its input is a bare, read-only array (`Bare`), and
// when the frozen array is a field of another object it holds (`Held`), which is the
// workaround.
import language.experimental.captureChecking
import language.experimental.separationChecking

object Filter:
  def write(plane: Array[Int]^, index: Int): Unit = plane(index) = 1

final class Plain(size: Int) extends caps.Mutable:
  private var plane: Array[Int]^ = new Array[Int](size)
  update def lent(): Unit = Filter.write(plane, 0)

final class Bare(input: Array[Byte]) extends caps.Mutable:
  private var plane: Array[Int]^ = new Array[Int](4)
  update def lent(): Unit = Filter.write(plane, input.length)

final class Input(val bytes: Array[Byte]^{})

final class Held(input: Input) extends caps.Mutable:
  private var plane: Array[Int]^ = new Array[Int](4)
  update def lent(): Unit = Filter.write(plane, input.bytes.length)
