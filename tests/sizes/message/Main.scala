package sizes

import anticipation.*
import fulminate.*

// A `Message` built by the `m` interpolator and rendered as text: what every error in Soundness
// reaches when it is printed.
object Main:
  def main(args: scala.Array[String]): Unit =
    val count = args.length
    val message = m"the letter to Romeo was read by $count of its recipients"
    java.lang.System.out.nn.println(message.text.s)
