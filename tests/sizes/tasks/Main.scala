package sizes

import anticipation.*
import contingency.*
import gossamer.*
import murmuration.*
import parasite.*
import rudiments.*

import probates.cancelProbate
import strategies.throwUnsafely
import threads.javascriptThreads

// Two tasks, whose results are gathered.
object Main:
  def main(args: scala.Array[String]): Unit =
    val names = supervise(List(async("Goneril"), async("Regan")).sequence.await())
    names.each: name => java.lang.System.out.nn.println(name)
