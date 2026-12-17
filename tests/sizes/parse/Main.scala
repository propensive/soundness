package sizes

import anticipation.*
import contingency.*
import gossamer.*
import hieroglyph.*
import jacinta.*
import turbulence.*

import codepages.utf8Codepage
import strategies.throwUnsafely

// The program of #2815: one small JSON object parsed by Jacinta and decoded to a case class.
object Main:
  case class Player(name: Text, age: Int)

  def main(args: scala.Array[String]): Unit =
    val player = t"""{ "name": "Yorick", "age": 23 }""".read[Json].as[Player]
    java.lang.System.out.nn.println(player.name.s)
