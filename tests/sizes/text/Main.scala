package sizes

import anticipation.*
import gossamer.*
import rudiments.*
import spectacular.*

// Ordinary operations on `Text`: interpolation, `show`, cutting and changing case.
object Main:
  def main(args: scala.Array[String]): Unit =
    val line = t"Now is the winter of our discontent, act ${args.length.show}"
    val words = line.cut(t" ")
    words.each: word =>
      java.lang.System.out.nn.println(word.s)

    java.lang.System.out.nn.println(line.upper.s)
