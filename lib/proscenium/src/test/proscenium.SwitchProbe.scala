                                                                                                  /*
┏━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┓
┃                                                                                                  ┃
┃                                                   ╭───╮                                          ┃
┃                                                   │   │                                          ┃
┃                                                   │   │                                          ┃
┃   ╭───────╮╭─────────╮╭───╮ ╭───╮╭───╮╌────╮╭────╌┤   │╭───╮╌────╮╭────────╮╭───────╮╭───────╮   ┃
┃   │   ╭───╯│   ╭─╮   ││   │ │   ││   ╭─╮   ││   ╭─╮   ││   ╭─╮   ││   ╭─╮  ││   ╭───╯│   ╭───╯   ┃
┃   │   ╰───╮│   │ │   ││   │ │   ││   │ │   ││   │ │   ││   │ │   ││   ╰─╯  ││   ╰───╮│   ╰───╮   ┃
┃   ╰───╮   ││   │ │   ││   │ │   ││   │ │   ││   │ │   ││   │ │   ││   ╭────╯╰───╮   │╰───╮   │   ┃
┃   ╭───╯   ││   ╰─╯   ││   ╰─╯   ││   │ │   ││   ╰─╯   ││   │ │   ││   ╰────╮╭───╯   │╭───╯   │   ┃
┃   ╰───────╯╰─────────╯╰────╌╰───╯╰───╯ ╰───╯╰────╌╰───╯╰───╯ ╰───╯╰────────╯╰───────╯╰───────╯   ┃
┃                                                                                                  ┃
┃    Soundness, version 0.63.0.                                                                    ┃
┃    © Copyright 2021-25 Jon Pretty, Propensive OÜ.                                                ┃
┃                                                                                                  ┃
┃    The primary distribution site is:                                                             ┃
┃                                                                                                  ┃
┃        https://soundness.dev/                                                                    ┃
┃                                                                                                  ┃
┃    Licensed under the Apache License, Version 2.0 (the "License"); you may not use this file     ┃
┃    except in compliance with the License. You may obtain a copy of the License at                ┃
┃                                                                                                  ┃
┃        https://www.apache.org/licenses/LICENSE-2.0                                               ┃
┃                                                                                                  ┃
┃    Unless required by applicable law or agreed to in writing,  software distributed under the    ┃
┃    License is distributed on an "AS IS" BASIS,  WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND,    ┃
┃    either express or implied. See the License for the specific language governing permissions    ┃
┃    and limitations under the License.                                                            ┃
┃                                                                                                  ┃
┗━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┛
                                                                                                  */
package proscenium

// Each function is written twice, as a `switch` and as the `match` it must agree with. Most
// are `hashed`, which is a `switch` of however few cases: a `switch` of these would be matched
// in turn, since that is quicker.
object SwitchProbe:
  extension [value](inline subject: value)
    inline def hashed[result](inline cases: PartialFunction[value, result]): result =
      ${Switchable.always[value, result]('subject, 'cases)}

  enum Genre:
    case Comedy, History, Tragedy, Romance

  case class Scene(play: String, act: Int)

  def play(name: String): Int = name.switch:
    case "Hamlet"    => 1
    case "Macbeth"   => 2
    case "Othello"   => 3
    case "Cymbeline" => 4
    case "Pericles"  => 5
    case "Coriolanus" => 6
    case "Aa"        => 7
    case "BB"        => 8
    case _           => 0

  def playMatched(name: String): Int = name match
    case "Hamlet"    => 1
    case "Macbeth"   => 2
    case "Othello"   => 3
    case "Cymbeline" => 4
    case "Pericles"  => 5
    case "Coriolanus" => 6
    case "Aa"        => 7
    case "BB"        => 8
    case _           => 0

  def pair(pair: (String, Char)): String = pair.hashed:
    case ("Hamlet", 'i')   => "Elsinore"
    case ("Hamlet", 'v')   => "a churchyard"
    case ("Macbeth", 'i')  => "a heath"
    case ("Macbeth", 'v')  => "Dunsinane"
    case ("Othello", 'i')  => "Venice"
    case ("Othello", 'v')  => "Cyprus"
    case other             => other(0)

  def pairMatched(pair: (String, Char)): String = pair match
    case ("Hamlet", 'i')   => "Elsinore"
    case ("Hamlet", 'v')   => "a churchyard"
    case ("Macbeth", 'i')  => "a heath"
    case ("Macbeth", 'v')  => "Dunsinane"
    case ("Othello", 'i')  => "Venice"
    case ("Othello", 'v')  => "Cyprus"
    case other             => other(0)

  // The act is bound in some cases, so only the play is hashed; two cases share a play.
  def scene(scene: Scene): Int = scene.hashed:
    case Scene("Hamlet", 3)       => -3
    case Scene("Hamlet", act)     => act
    case Scene("Macbeth", act)    => act*10
    case Scene("Othello", _)      => 100
    case Scene("Cymbeline", act) if act > 2 => 200
    case Scene("Pericles", 1)     => 300

  def sceneMatched(scene: Scene): Int = scene match
    case Scene("Hamlet", 3)       => -3
    case Scene("Hamlet", act)     => act
    case Scene("Macbeth", act)    => act*10
    case Scene("Othello", _)      => 100
    case Scene("Cymbeline", act) if act > 2 => 200
    case Scene("Pericles", 1)     => 300

  def genre(genre: Genre, late: Boolean): Int = (genre, late).hashed:
    case (Genre.Comedy, false)                   => 1
    case (Genre.Comedy, true)                    => 2
    case (Genre.History, false)                  => 3
    case (Genre.History, true)                   => 4
    case (Genre.Tragedy, false | true)           => 5
    case (Genre.Romance, true)                   => 6

  def genreMatched(genre: Genre, late: Boolean): Int = (genre, late) match
    case (Genre.Comedy, false)                   => 1
    case (Genre.Comedy, true)                    => 2
    case (Genre.History, false)                  => 3
    case (Genre.History, true)                   => 4
    case (Genre.Tragedy, false | true)           => 5
    case (Genre.Romance, true)                   => 6

  def number(value: Long): Int = value.hashed:
    case 1L | 10L | 100L  => 1
    case 1000L            => 2
    case -1L              => 3
    case 1000000000000L   => 4
    case 7L               => 5

  def numberMatched(value: Long): Int = value match
    case 1L | 10L | 100L  => 1
    case 1000L            => 2
    case -1L              => 3
    case 1000000000000L   => 4
    case 7L               => 5

  case class Line(play: String, act: Int, scene: Int, verse: Boolean)
  case class Cue(line: Line, genre: Genre)

  // Four fields, of which the scene is bound or ignored and so is not hashed.
  def line(line: Line): Int = line.hashed:
    case Line("Hamlet", 1, _, true)       => 1
    case Line("Hamlet", 1, scene, false)  => scene
    case Line("Hamlet", 3, 1, true)       => 3
    case Line("Macbeth", 5, _, true)      => 4
    case Line("Othello", 2, scene, false) => -scene
    case Line(_, _, _, _)                 => 0

  def lineMatched(line: Line): Int = line match
    case Line("Hamlet", 1, _, true)       => 1
    case Line("Hamlet", 1, scene, false)  => scene
    case Line("Hamlet", 3, 1, true)       => 3
    case Line("Macbeth", 5, _, true)      => 4
    case Line("Othello", 2, scene, false) => -scene
    case Line(_, _, _, _)                 => 0

  // A case class within a case class, and an enumeration beside it.
  def cue(cue: Cue): Int = cue.hashed:
    case Cue(Line("Hamlet", 1, _, _), Genre.Tragedy)  => 1
    case Cue(Line("Hamlet", 2, _, _), Genre.Tragedy)  => 2
    case Cue(Line("Hamlet", 1, _, _), Genre.Comedy)   => 3
    case Cue(Line("Macbeth", 1, _, _), Genre.Tragedy) => 4
    case _                                            => 0

  def cueMatched(cue: Cue): Int = cue match
    case Cue(Line("Hamlet", 1, _, _), Genre.Tragedy)  => 1
    case Cue(Line("Hamlet", 2, _, _), Genre.Tragedy)  => 2
    case Cue(Line("Hamlet", 1, _, _), Genre.Comedy)   => 3
    case Cue(Line("Macbeth", 1, _, _), Genre.Tragedy) => 4
    case _                                            => 0

  def named(name: String): Int = PerfectHashProbe.named(name)

  // How many times the subject of a switch is evaluated.
  def evaluations(): Int =
    var count = 0
    def subject(): String = { count += 1; "Othello" }

    subject().hashed:
      case "Hamlet"  => ()
      case "Macbeth" => ()
      case "Othello" => ()
      case "Lear"    => ()
      case _         => ()

    count

  // The result a function gives, or `None` if it matches nothing.
  def outcome[result](block: => result): Option[result] =
    try Some(block) catch case error: scala.MatchError => None
