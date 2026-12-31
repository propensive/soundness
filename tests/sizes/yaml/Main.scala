package sizes

import anticipation.*
import contingency.*
import gossamer.*
import hieroglyph.*
import turbulence.*
import ypsiloid.*

import codepages.utf8Codepage
import strategies.throwUnsafely

// The same small object as `parse`, written as YAML.
object Main:
  case class Player(name: Text, age: Int)

  def main(args: scala.Array[String]): Unit =
    val player = t"name: Yorick\nage: 23\n".read[Yaml].as[Player]
    java.lang.System.out.nn.println(player.name.s)
