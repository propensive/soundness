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
┃    Soundness, version 0.64.0.                                                                    ┃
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
package abscission

import scala.reflect.Selectable.reflectiveSelectable

// What the tests shrink: a small troupe of players, with one of every kind of thing the
// analysis has a rule for, and beside each thing which is used, one which is not. `Globe` is
// its entry point, and leaves a transcript of the performance where the JVM keeps properties,
// since the closed world is loaded by a classloader which shares nothing else with the tests.
//
// It is written with the JDK's and the standard library's types alone, so that the world which
// is reached from it is small.
trait Player:
  def name: String
  def line: String
  def speak: String = Primitive.concat(Primitive.concat(name, ": "), line)
  def bow: String = Wardrobe.costume(name)

// Says a line after another has said it.
trait Echoed extends Player:
  abstract override def speak: String = Primitive.concat(super.speak, " (echoed)")

class Hamlet extends Player:
  def name: String = "Hamlet"
  def line: String = "To be, or not to be"
  def soliloquy: String = Wardrobe.costume("Hamlet")

class Horatio extends Player:
  def name: String = "Horatio"
  def line: String = "Good night, sweet prince"

class Ghost extends Horatio, Echoed:
  override def name: String = "Ghost"

// Never cast: nothing makes one, so its initialization, and what that needs, is not kept.
class Yorick(skull: String) extends Hamlet:
  val jest: String = Wardrobe.costume(skull)
  override def line: String = "Alas"

object Wardrobe:
  val stock: String = "motley"
  def costume(name: String): String = Primitive.concat(Primitive.concat(name, " in "), stock)

object Prompter:
  def cue(act: Int): String = Primitive.concat("Act ", String.valueOf(act).nn)
  def interval(minutes: Int): String = Primitive.concat(String.valueOf(minutes).nn, " minutes")

final class Ducats(val amount: Int) extends scala.AnyVal:
  def plus(that: Ducats): Ducats = Ducats(amount + that.amount)
  def minus(that: Ducats): Ducats = Ducats(amount - that.amount)
  def text: String = Primitive.concat(String.valueOf(amount).nn, " ducats")

enum Humour derives Discernible:
  case Sanguine, Choleric, Melancholic, Phlegmatic

  def warm: Boolean = this == Sanguine || this == Choleric
  def dry: Boolean = this == Choleric || this == Melancholic

case class Cue(act: Int, scene: Int) derives Discernible:
  def next: Cue = Cue(act, scene + 1)
  def previous: Cue = Cue(act, scene - 1)

sealed trait Part
case class Speech(text: String) extends Part
case class Dialogue(first: Part, second: Part) extends Part
case class Aside(text: String) extends Part

object Even:
  def unapply(value: Int): Option[Int] = if value%2 == 0 then Some(value/2) else None

trait Critic:
  def review(play: String): String

class Fool:
  def jest(times: Int): String = Primitive.trim(Primitive.repeat("hey nonny ", times))
  def caper: String = "caper"

object Stage:
  object Trapdoor:
    def depth: Int = 3

  class Curtain(val colour: String):
    def draw: String = Primitive.concat(colour, " curtain")

  val boards: String = "oak"

class Building(val materials: String)

// Its box is used and it is not: it is kept for the box to be in, with nothing of its own.
object Playhouse extends Building(Wardrobe.costume("thatch")):
  val capacity: Int = Primitive.length(Wardrobe.stock)

  class Box(val seats: Int):
    def price: Int = seats*6

class Troupe:
  lazy val patron: String = "Lord Chamberlain"
  lazy val rival: String = Prompter.interval(15)

trait Herald:
  def title: String = "herald"
  def announce: String = Primitive.concat("Hear ye, ", title)

// Reached only through an import of its members, which no tree shows a path to.
object Chorus extends Herald:
  val verse: String = "O for a Muse of fire"
  override def title: String = "chorus"
  def lines: Int = Primitive.length(verse)

trait Verse:
  def scan: String = "verse"

trait Blank extends Verse:
  override def scan: String = "blank verse"

// A lambda of this type is compiled as a class, since it has a field; and the class calls
// whichever `scan` comes next after its own.
trait Rhymed extends Blank:
  val foot: String = "iambs"
  override def scan: String = Primitive.concat(Primitive.concat(super.scan, " in "), foot)
  def stress(syllable: Int): Int

trait Backdrop:
  def text: String

trait Scene:
  val setting: Backdrop

// Its field is implemented by an object.
class Heath extends Scene:
  object setting extends Backdrop:
    def text: String = "a heath"

// Made by reflection alone, with a constructor which is not its first.
class Prop(val name: String):
  def this() = this("skull")

class Mask:
  def text: String = "mask"

// An enumeration of Java's, whose values the JDK asks its class for.
enum Season extends java.lang.Enum[Season]:
  case Winter, Summer

class Tally(val count: Int):
  def +(more: Int): Int = count + more

class Role(val lines: Int):
  def this() = this(7)

// Never cast, though something asks whether one is ready.
class Understudy extends Role():
  def ready: String = "ready"

class Tiring:
  class Costume

  def fits(garment: Any): Boolean = garment match
    case _: Costume => true
    case _          => false

// What is written of it is its seal, which only a method nothing calls refers to by name.
class Letter(seal: String) extends java.io.Serializable:
  @transient lazy val opened: String = Primitive.concat(seal, ", opened")
  def wax: String = seal

class Bell

object Bell:
  @scala.annotation.static def toll(times: Int): Int = times + 1

class Guest:
  def name: String = "guest"

object Door:
  import scala.language.unsafeNulls

  def greet(guest: Guest | Null): String = guest.name

// Its one method is compiled with a name which is not the one it is written with.
object Ledger:
  @scala.annotation.targetName("credit")
  def +(amount: Int): Int = amount + 1

  def debit(amount: Int): Int = amount - 1

// Pinned, in one of the worlds the tests make: what it calls is then known only from its
// bytecode, by the name `credit`.
object Steward:
  def reckon: Int = Ledger + 4

object Globe extends Runnable:
  def call(understudy: Understudy | Null): String =
    if understudy == null then "nobody" else understudy.ready


  inline def twice(inline value: Int): Int = value + value

  def words(part: Part): Int = part match
    case Speech(text)            => Primitive.split(text, " ").length
    case Dialogue(first, second) => words(first) + words(second)
    case Aside(text)             => Primitive.length(text)

  def seats(pit: Int, gallery: Int = 300)(boxes: Int = pit/10): Int = pit + gallery + boxes

  def perform(): String =
    val transcript: StringBuilder = new StringBuilder()
    def say(text: String): Unit = transcript.append(text).nn.append('\n')
    val players: scala.List[Player] = scala.List(Hamlet(), Ghost())
    players.foreach { player => say(player.speak) }
    say(Prompter.cue(3))
    say(Ducats(30).plus(Ducats(12)).text)
    say(String.valueOf(Humour.values.length).nn)
    say(String.valueOf(Humour.Choleric.warm).nn)
    say(Universal.toString(Humour.valueOf("Melancholic")))
    say(Universal.toString(Cue(3, 1).next))
    say(String.valueOf((Cue(3, 1) == Cue(3, 1))).nn)
    val dialogue = Dialogue(Speech("to be"), Dialogue(Speech("or not"), Speech("to be")))
    say(String.valueOf(words(dialogue)).nn)

    8 match
      case Even(half) => say(Primitive.concat("half ", String.valueOf(half).nn))
      case _          => say("odd")

    val critic: Critic = play => Primitive.concat(play, " is a hit")
    say(critic.review("Hamlet"))
    val fool: { def jest(times: Int): String } = Fool()
    say(fool.jest(2))
    say(Stage.Curtain("red").draw)
    say(String.valueOf(Playhouse.Box(4).price).nn)
    say(String.valueOf(Stage.Trapdoor.depth).nn)
    say(Troupe().patron)
    say(String.valueOf(twice(21)).nn)
    say(String.valueOf(seats(500)()).nn)
    import Chorus.*
    say(String.valueOf(lines).nn)
    say(announce)
    val rhymed: Rhymed = syllable => syllable%2
    say(rhymed.scan)
    val scene: Scene = Heath()
    say(scene.setting.text)
    val property: Class[?] = Class.forName("abscission.Prop").nn
    val prop: Any = property.getDeclaredConstructor().nn.newInstance()
    say(Universal.cast[Prop](prop).name)
    say(classOf[Mask].getDeclaredConstructor().nn.newInstance().nn.text)
    say(Universal.toString(java.util.EnumSet.of(Season.Winter, Season.Summer).nn))
    val tally: { def +(more: Int): Int } = Tally(1)
    say(String.valueOf((tally + 1)).nn)
    say(call(null))
    say(String.valueOf(Tiring().fits("doublet")).nn)
    say(String.valueOf(Bell.toll(11)).nn)
    say(Door.greet(Guest()))
    say(String.valueOf(Steward.reckon).nn)
    val bytes: java.io.ByteArrayOutputStream = java.io.ByteArrayOutputStream()
    val output: java.io.ObjectOutputStream = java.io.ObjectOutputStream(bytes)
    output.writeObject(Humour.Phlegmatic)
    output.writeObject(Cue(5, 2))
    val letter: Letter = Letter("a seal")
    say(letter.opened)
    output.writeObject(letter)
    output.close()

    val input: java.io.ObjectInputStream =
      java.io.ObjectInputStream(java.io.ByteArrayInputStream(bytes.toByteArray))

    say(String.valueOf(Universal.eq(input.readObject().nn, Humour.Phlegmatic)).nn)
    say(Universal.toString(input.readObject().nn))
    say(Universal.cast[Letter](input.readObject().nn).opened)
    Universal.toString(transcript)

  // What a test calls the closed world's own `Globe` through, since `Runnable` is the JDK's,
  // and so is the one type the two classloaders share.
  def run(): Unit =
    System.setProperty("abscission.globe", perform())
    ()

  def main(args: scala.Array[String]): Unit = run()
