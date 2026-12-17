package sizes

import soundness.*

import codepages.utf8Codepage
import strategies.throwUnsafely

// The `parse` program again, with every name reached through the umbrella's exports.
object Main:
  case class Player(name: Text, age: Int)

  def main(args: scala.Array[String]): Unit =
    val player = t"""{ "name": "Yorick", "age": 23 }""".read[Json].as[Player]
    java.lang.System.out.nn.println(player.name.s)
