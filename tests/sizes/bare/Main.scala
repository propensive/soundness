package sizes

// The floor: a program which uses nothing of Soundness, so its size is what the Scala.js runtime
// and `java.lang.System.out` cost alone.
object Main:
  def main(args: scala.Array[String]): Unit =
    java.lang.System.out.nn.println("But soft, what light through yonder window breaks?")
