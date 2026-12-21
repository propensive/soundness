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
package jacinta

import soundness.*

import scala.language.dynamics

import codepages.utf8Codepage
import strategies.throwUnsafely
import threads.virtualThreads
import probates.cancelProbate
import formatting.compactJsonFormatting

import discriminables.jsonByKindDiscriminable
import errorDiagnostics.stackTracesDiagnostics
import proscenium.dysasymptotics.linearSize

case class Sonnet(number: Int, firstLine: Text) derives Discernible

case class InvalidState(name: String) extends Exception("Not a valid state: "+name)

case class Empty() derives Discernible
case class Inner(n: Int) derives Discernible
case class Outer(inner: Inner) derives Discernible
case class NamedOuter(name: Text, inner: Inner)
case class OptLine(line: Option[Int])
case class OptionalLine(line: Optional[Int])
case class OptInner(inner: Optional[Inner] = Unset)
case class Song(number: Int, title: Text)
case class SongOpt(number: Int, title: Optional[Text])
case class WithDefault(name: Text, age: Int = 18) derives Discernible
case class Marked(@memo(t"the count") n: Int)
case class Renamed(@name[Json](t"first_name") firstName: Text, @name(t"yob") year: Int)
  derives Discernible

enum Choice:
  case First(value: Int)
  case Second(value: Text)

enum Shape derives Discernible:
  case Circle(radius: Double)
  case Square(side: Double)

enum Status derives Discernible:
  @name[Json](t"ok") case Active(since: Int)
  @name(t"gone")     case Removed(at: Int)
                     case Pending(at: Int)

// A default which is not a constant: each absent `line` takes the next number.
object Prompter:
  val cues: java.util.concurrent.atomic.AtomicInteger = java.util.concurrent.atomic.AtomicInteger()

case class Cue(act: Int, line: Int = Prompter.cues.incrementAndGet())

case class Person(name: Text, age: Int) derives Discernible
case class Court(lords: List[Person], king: Person, heir: Option[Person]) derives Discernible

case class CueOption(act: Int, scene: Option[Int]) derives Discernible
case class CueOptional(act: Int, scene: Optional[Int]) derives Discernible

// Wide enough that a staged parser finds its fields by a perfect hash of their names rather
// than by comparing with each in turn.
case class Tally
  ( acts: Int, scenes: Int, lines: Int, songs: Int, deaths: Int, duels: Int, ghosts: Int, fools: Int )
  derives Discernible

enum Rank derives Discernible:
  case Lord(person: Person)
  case King(person: Person)
  case Heir(person: Person)

case class NewCourt(members: List[Rank]) derives Discernible

case class Scene(number: Int, place: String) derives Discernible
case class Act(number: Int, scenes: List[Scene]) derives Discernible
case class Play(title: String, opening: Act) derives Discernible

enum Animal derives Discernible:
  case Dog(name: Text)
  case Cat(name: Text)

case class Noble(name: Text, age: Int) derives Discernible
case class Duel(hero: Noble, rival: Noble) derives Discernible

case class Cabal(head: Noble, members: List[Noble]) derives Discernible

// Recursion through a collection (#1429), direct recursion, recursion through a map, and a generic
// product used over a recursive type (which must stay structurally derived, not mis-read as a codec).
case class Tree(value: Text, children: List[Tree]) derives Discernible
case class Counts(counts: Map[Text, Int], tag: Text) derives Discernible
case class TreeOpt(value: Text, child: Optional[TreeOpt]) derives Discernible
case class Forest(trees: Map[Text, Tree]) derives Discernible
case class Boxed[value](value: value) derives Discernible

// Read by a hand-written `Json.Parsable` in the direct-parsing tests.
case class DirectPoint(x: Int, y: Int) derives Discernible

// For the codec modes: a record that generates its codec once with `derives`, and a pair of
// mutually recursive records.
case class JDeclared(id: Int, name: Text) derives Json.Direct, Discernible
case class JPing(n: Int, pongs: List[JPong]) derives Discernible
case class JPong(n: Int, pings: List[JPing]) derives Discernible


object Tests extends Suite("json", m"Jacinta Tests"):
  def run(): Unit =
    suite(m"Parsing tests"):
      test(m"Parse a number"):
        t"42".read[Json].as[Int]
      . assert(_ == 42)

      test(m"Parse a string"):
        val s = t"\"string\"".read[Json]
        s.as[Text]
      . assert(_ == t"string")

      test(m"Parse true"):
        t"true".read[Json].as[Boolean]
      . assert(identity)

      test(m"Parse false"):
        t"false".read[Json].as[Boolean]
      . assert(!_)

      test(m"Parse float"):
        t"3.1415".read[Json].as[Float]
      . assert(_.coincides(3.1415f))

      test(m"Parse double"):
        t"3.1415926".read[Json].as[Double]
      . assert(_.coincides(3.1415926))

      test(m"Parse a long"):
        t"1234567890123".read[Json].as[Long]
      . assert(_ == 1234567890123L)

      test(m"Parse a negative integer"):
        t"-99".read[Json].as[Int]
      . assert(_ == -99)

      test(m"Parse zero"):
        t"0".read[Json].as[Int]
      . assert(_ == 0)

      test(m"Parse null as Unit"):
        t"null".read[Json].as[Unit]
      . assert(_ == ())

      test(m"Parse an empty array"):
        t"[]".read[Json].as[List[Int]]
      . assert(_ == Nil)

      test(m"Parse an array of numbers"):
        t"[1, 2, 3]".read[Json].as[List[Int]]
      . assert(_ == List(1, 2, 3))

      test(m"Parse an empty object"):
        t"{}".read[Json].as[Empty]
      . assert(_ == Empty())

      test(m"Parse a string with newline escape"):
        t""""line1\\nline2"""".read[Json].as[Text]
      . assert(_ == t"line1\nline2")

      test(m"Parse a string with tab escape"):
        t""""a\\tb"""".read[Json].as[Text]
      . assert(_ == t"a\tb")

      test(m"Parse a string with escaped backslash"):
        t""""a\\\\b"""".read[Json].as[Text]
      . assert(_ == t"a\\b")

      test(m"Parse a nested object"):
        t"""{"inner":{"n":42}}""".read[Json].as[Outer]
      . assert(_ == Outer(Inner(42)))

    // A missing `Inspectable` is never a compile error, so coverage is held in place by
    // asserting on the renderings: `fallbacks` returns those which used a marked fallback.
    suite(m"Equality"):
      test(m"A number is the same number however it is written"):
        ( t"1".read[Json] == t"1.0".read[Json], t"100".read[Json] == t"1e2".read[Json],
          t"0.5".read[Json] == t"5e-1".read[Json], t"1".read[Json] == t"2".read[Json] )
      . assert(_ == (true, true, true, false))

      test(m"An object is the same object with its members in another order"):
        val first = t"""{"a": 1, "b": [1, 2]}""".read[Json]
        val second = t"""{"b": [1.0, 2], "a": 1}""".read[Json]

        val discernible = summon[Json is Discernible]

        (first == second, discernible.hash(first) == discernible.hash(second))
      . assert(_ == (true, true))

      test(m"Objects with different members are different"):
        t"""{"a": 1, "b": 2}""".read[Json] == t"""{"a": 1, "b": 3}""".read[Json]
      . assert(_ == false)

      test(m"The order of an object's members can be made significant"):
        import equalities.representationalJsonEquality
        val first = t"""{"a": 1, "b": 2}""".read[Json]
        val second = t"""{"b": 2, "a": 1}""".read[Json]

        (first == second, first == t"""{"a": 1, "b": 2}""".read[Json])
      . assert(_ == (false, true))

      test(m"How a number is written can be made significant"):
        import equalities.representationalJsonEquality
        (t"1".read[Json] == t"1.0".read[Json], t"1.0".read[Json] == t"1.0".read[Json])
      . assert(_ == (false, true))

    suite(m"Native-rendering coverage"):
      test(m"a Json document inspects compactly, whatever formatting is in scope"):
        t"puck".in[Json].inspect
      . assert(_ == t""""puck"""")

      test(m"a bare Json.Ast is marked apart from the document wrapping it"):
        Json.Ast("puck").inspect
      . assert(_ == t"\"puck\"ᵃˢᵗ")

      test(m"jacinta's types inspect natively"):
        Inspectable.fallbacks
         ( t"puck".in[Json].inspect, 42.in[Json].inspect, Json.Ast("puck").inspect,
           Json.Ast(42L).inspect )
      . assert(_ == Nil)

    suite(m"Serialization"):
      test(m"Serialize string"):
        t"puck".in[Json].show
      . assert(_ == t""""puck"""")

      test(m"Serialize double"):
        3.14159.in[Json].show
      . assert(_ == t"3.14159")

      test(m"Serialize true"):
        true.in[Json].show
      . assert(_ == t"true")

      test(m"Serialize false"):
        false.in[Json].show
      . assert(_ == t"false")

      test(m"A Json constructed from an Int holds that Int"):
        val number: Int = 1234
        (Json(number).show, Json(number).as[Int])
      . assert(_ == (t"1234", 1234))

      test(m"A Json constructed from a negative Short holds it"):
        val number: Short = -7
        Json(number).show
      . assert(_ == t"-7")

      test(m"A Json constructed from a Byte holds it"):
        val number: Byte = 99
        Json(number).show
      . assert(_ == t"99")

      test(m"A Json constructed from a large Long keeps every digit"):
        Json(1_791_057_911_278L).show
      . assert(_ == t"1791057911278")

      test(m"A Json constructed from a Float holds it"):
        Json(1.5f).show
      . assert(_ == t"1.5")

      test(m"Serialize Int"):
        42.in[Json].show
      . assert(_ == t"42")

      test(m"Serialize Long"):
        9876543210L.in[Json].show
      . assert(_ == t"9876543210")

      test(m"Serialize Unit as null"):
        ().in[Json].show
      . assert(_ == t"null")

      test(m"Serialize a list of integers"):
        (List(1, 2, 3): List[Int]).in[Json].show
      . assert(_ == t"[1,2,3]")

      test(m"Serialize an empty list"):
        (List[Int](): List[Int]).in[Json].show
      . assert(_ == t"[]")

      test(m"Serialize a list of strings"):
        (List(t"a", t"b"): List[Text]).in[Json].show
      . assert(_ == t"""["a","b"]""")

      test(m"Serialize a map"):
        Map(t"a" -> 1, t"b" -> 2).in[Json].show
      . assert: result =>
          result == t"""{"a":1,"b":2}""" || result == t"""{"b":2,"a":1}"""

      test(m"Serialize a string containing a newline escapes it"):
        t"a\nb".in[Json].show
      . assert(_ == t""""a\\nb"""")

      test(m"Serialize a string containing a tab escapes it"):
        t"a\tb".in[Json].show
      . assert(_ == t""""a\\tb"""")

      test(m"Serialize a string containing a backslash escapes it"):
        t"a\\b".in[Json].show
      . assert(_ == t""""a\\\\b"""")

      test(m"Serialize case class with Option as None"):
        CueOption(1, None).in[Json].show
      . assert(_ == t"""{"act":1}""")

      test(m"Serialize case class with Option as Some"):
        CueOption(1, Some(2)).in[Json].show
      . assert(_ == t"""{"act":1,"scene":2}""")

      test(m"Serialize case class with Optional as Unset"):
        CueOptional(1, Unset).in[Json].show
      . assert(_ == t"""{"act":1}""")

      test(m"Serialize case class with present Optional"):
        CueOptional(1, 2).in[Json].show
      . assert(_ == t"""{"act":1,"scene":2}""")

      test(m"Serialize a nested case class"):
        NamedOuter(t"hello", Inner(7)).in[Json].show
      . assert(_ == t"""{"name":"hello","inner":{"n":7}}""")

    suite(m"Misc tests"):
      test(m"Serialize to Json"):
        Sonnet(18, t"Shall I compare thee").in[Json]
      . assert(_ == Json.make(number = 18.in[Json], firstLine = t"Shall I compare thee".in[Json]))

      test(m"Parse from JSON"):
        t"""{"x": 1}""".read[Json]
      . assert(_ == Json.make(x = 1.in[Json]))

      test(m"Read case class"):
        t"""{"number": 18, "firstLine": "Shall I compare thee"}""".read[Json].as[Sonnet]
      . assert(_ == Sonnet(18, t"Shall I compare thee"))

      test(m"@name[Json] and bare @name rename keys when encoding"):
        Renamed(t"Nym", 1599).in[Json].show
      . assert(_ == t"""{"first_name":"Nym","yob":1599}""")

      test(m"@name renames round-trip"):
        Renamed(t"Nym", 1599).in[Json].as[Renamed]
      . assert(_ == Renamed(t"Nym", 1599))

      test(m"Extract an absent Option"):
        t"""{"page": 1}""".read[Json].as[OptLine].line
      . assert(_ == None)

      test(m"Extract an option"):
        t"""{"line": 1}""".read[Json].as[OptLine].line
      . assert(_ == Some(1))

      test(m"Extract a present Optional"):
        t"""{"line": 1}""".read[Json].as[OptionalLine].line
      . assert(_ == 1)

      test(m"Extract an absent Optional"):
        t"""{"page": 1}""".read[Json].as[OptionalLine].line
      . assert(_ == Unset)

      test(m"Extract an explicit null Optional as Unset"):
        t"""{"line": null}""".read[Json].as[OptionalLine].line
      . assert(_ == Unset)

      test(m"Decode a present Optional product field"):
        t"""{"inner":{"n":42}}""".read[Json].as[OptInner].inner
      . assert(_ == Inner(42))

      test(m"Decode an absent Optional product field"):
        t"""{}""".read[Json].as[OptInner].inner
      . assert(_ == Unset)

      test(m"Decode a top-level null to an Optional as Unset"):
        t"""null""".read[Json].as[Optional[Int]]
      . assert(_ == Unset)

      test(m"Extract a None"):
        t"""{"page": 1}""".read[Json].as[OptLine].line
      . assert(_ == None)

      test(m"Access an absent Optional dynamically"):
        import dynamicAccess.dynamicJson
        t"""{"y": 1}""".read[Json].missing.as[Optional[Int]]
      . assert(_ == Unset)

      test(m"Apply a case-class default when the field is omitted"):
        t"""{"name": "Nym"}""".read[Json].as[WithDefault]
      . assert(_ == WithDefault(t"Nym", 18))

      test(m"An explicit value overrides a case-class default"):
        t"""{"name": "Nym", "age": 30}""".read[Json].as[WithDefault]
      . assert(_ == WithDefault(t"Nym", 30))

    suite(m"Optionality policy tests"):
      test(m"An absent Option field is None by default"):
        t"""{"page": 1}""".read[Json].as[OptLine].line
      . assert(_ == None)

      test(m"An explicit null Option field is None by default"):
        t"""{"line": null}""".read[Json].as[OptLine].line
      . assert(_ == None)

      test(m"A wrong-typed Optional field raises NotType by default"):
        capture[Json.Error](t"""{"line": "one"}""".read[Json].as[OptionalLine]).reason
      . assert(_ == Json.Error.Reason.NotType(Json.Primitive.String, Json.Primitive.Number))

      test(m"A wrong-typed Option field raises NotType by default"):
        capture[Json.Error](t"""{"line": "one"}""".read[Json].as[OptLine]).reason
      . assert(_ == Json.Error.Reason.NotType(Json.Primitive.String, Json.Primitive.Number))

      test(m"Strict absence raises Absent for an absent Optional field"):
        import optionalityOptions.strictJsonAbsence
        capture[Json.Error](t"""{"page": 1}""".read[Json].as[OptionalLine]).reason
      . assert(_ == Json.Error.Reason.Absent)

      test(m"Strict absence raises Absent for an absent Option field"):
        import optionalityOptions.strictJsonAbsence
        capture[Json.Error](t"""{"page": 1}""".read[Json].as[OptLine]).reason
      . assert(_ == Json.Error.Reason.Absent)

      test(m"Strict absence still reads an explicit null as Unset"):
        import optionalityOptions.strictJsonAbsence
        t"""{"line": null}""".read[Json].as[OptionalLine].line
      . assert(_ == Unset)

      test(m"Strict nulls hand a null Optional field to the inner decoder"):
        import optionalityOptions.strictJsonNulls
        capture[Json.Error](t"""{"line": null}""".read[Json].as[OptionalLine]).reason
      . assert(_ == Json.Error.Reason.NotType(Json.Primitive.Null, Json.Primitive.Number))

      test(m"Strict nulls hand a null Option field to the inner decoder"):
        import optionalityOptions.strictJsonNulls
        capture[Json.Error](t"""{"line": null}""".read[Json].as[OptLine]).reason
      . assert(_ == Json.Error.Reason.NotType(Json.Primitive.Null, Json.Primitive.Number))

      test(m"Strict nulls still read an absent Optional field as Unset"):
        import optionalityOptions.strictJsonNulls
        t"""{"page": 1}""".read[Json].as[OptionalLine].line
      . assert(_ == Unset)

      test(m"Lenient faults read a wrong-typed Optional field as Unset"):
        import optionalityOptions.lenientJsonFaults
        t"""{"line": "one"}""".read[Json].as[OptionalLine].line
      . assert(_ == Unset)

      test(m"Lenient faults read a wrong-typed Option field as None"):
        import optionalityOptions.lenientJsonFaults
        t"""{"line": "one"}""".read[Json].as[OptLine].line
      . assert(_ == None)

      test(m"Lenient faults read a malformed Optional product field as Unset"):
        import optionalityOptions.lenientJsonFaults
        t"""{"inner": {"n": "zero"}}""".read[Json].as[OptInner].inner
      . assert(_ == Unset)

      test(m"Lenient faults leave a well-typed Optional field alone"):
        import optionalityOptions.lenientJsonFaults
        t"""{"line": 7}""".read[Json].as[OptionalLine].line
      . assert(_ == 7)

      test(m"Policies apply per format: a strict JSON absence leaves a lenient default elsewhere"):
        summon[Decodable.Absence in Text].strict
      . assert(_ == false)

    suite(m"Generic derivation tests"):
      val regan =
        test(m"Serialize a simple case class"):
          Person(t"Regan", 20).in[Json].show
        .check(_ == t"""{"name":"Regan","age":20}""")

      val kent = t"""{"name": "Kent", "age": 48}"""
      val edgar = t"""{"name": "Edgar", "age": 30}"""
      val lear = t"""{"name": "Lear", "age": 80}"""

      val court = t"""{"lords": [$kent, $edgar], "king": $lear, "heir": $regan}"""

      val reganObj = test(m"Extract a Person"):
        regan.read[Json].as[Person]
      .check(_ == Person(t"Regan", 20))

      val learObj = test(m"Extract a different person"):
        lear.read[Json].as[Person]
      .check(_ == Person(t"Lear", 80))

      test(m"Extract a court"):
        court.read[Json].as[Court]
      . assert(_ == Court(List(Person(t"Kent", 48), Person(t"Edgar", 30)), learObj, Some(reganObj)))

      test(m"Extract a court directly"):
        court.read[Court in Json]
      . assert(_ == Court(List(Person(t"Kent", 48), Person(t"Edgar", 30)), learObj, Some(reganObj)))

      val reganCoproduct = test(m"Serialize a coproduct"):
        val regan: Rank = Rank.Heir(reganObj)
        regan.in[Json].show
      .check(_ == t"""{"person":{"name":"Regan","age":20},"kind":"Heir"}""")

      test(m"Decode a coproduct"):
        reganCoproduct.read[Json].as[Rank]
      . assert(_ == Rank.Heir(reganObj))

      test(m"Decode a coproduct as a precise subtype"):
        reganCoproduct.read[Json].as[Rank.Heir]
      . assert(_ == Rank.Heir(reganObj))

      import Rank.*
      val newCourt = NewCourt(List(Heir(reganObj), King(learObj), Lord(Person(t"Kent", 48)),
          Lord(Person(t"Edgar", 30))))

      val newCourtText = test(m"Serialize NewCourt"):
        newCourt.in[Json].show
      .check(_ == t"""{"members":[{"person":{"name":"Regan","age":20},"kind":"Heir"},{"person":{"name":"Lear","age":80},"kind":"King"},{"person":{"name":"Kent","age":48},"kind":"Lord"},{"person":{"name":"Edgar","age":30},"kind":"Lord"}]}""")

      test(m"Decode a NewCourt"):
        newCourtText.read[Json].as[NewCourt]
      . assert(_ == newCourt)

      test(m"Update a JSON object dynamically"):
        import dynamicAccess.dynamicJson
        val kent = t"""{"name": "Kent", "age": 48}""".as[Json]
        val kent2 = kent.age = 49
        kent2.as[Person]
      . assert(_ == Person("Kent", 49))

      test(m"Update a JSON array dynamically"):
        import dynamicAccess.dynamicJson
        val array = t"""[1, 2, 3]""".as[Json]
        val array2 = array(1) = 5
        array2.as[List[Int]]
      . assert(_ == List(1, 5, 3))

      val play = Play("Macbeth", Act(1, List(Scene(1, "A heath")))).in[Json]

      test(m"Lens update on JSON"):
        import dynamicAccess.dynamicJson
        val play2 = play.lens(_.opening.number = 2.in[Json])
        play2.as[Play]
      . assert(_ == Play("Macbeth", Act(2, List(Scene(1, "A heath")))))

      test(m"Lens update on JSON in a dynamically block"):
        dynamically[Json]:
          val play2 = play.lens(_.opening.number = 2.in[Json])
          play2.as[Play]
      . assert(_ == Play("Macbeth", Act(2, List(Scene(1, "A heath")))))

      test(m"A lens assigns an encodable value with no conversion in scope"):
        import dynamicAccess.dynamicJson
        play.lens(_.opening.number = 2).as[Play]
      . assert(_ == Play("Macbeth", Act(2, List(Scene(1, "A heath")))))

      test(m"A lens through an optic assigns a case class with no conversion"):
        import dynamicAccess.dynamicJson
        play.lens(_.opening.scenes(Prim) = Scene(1, "-")).as[Play]
      . assert(_ == Play("Macbeth", Act(1, List(Scene(1, "-")))))

      test(m"A lens on JSON with no permission names the import which grants it"):
        demilitarize(play.lens(_.opening.number = 2)).map(_.message)
      . assert(_.exists(_.contains("import dynamicAccess.dynamicJson")))

      test(m"A lens on JSON refuses a value which is not encodable, as that"):
        import dynamicAccess.dynamicJson
        demilitarize(play.lens(_.opening.number = new Object())).map(_.message)
      . assert(_.exists(_.contains("no `Json.Encodable` instance for `Object`")))

      test(m"Lens update with optic on JSON"):
        import dynamicAccess.dynamicJson
        val play2 = play.lens(_.opening.scenes(Prim) = Scene(1, "-"))
        play2.as[Play]
      . assert(_ == Play("Macbeth", Act(1, List(Scene(1, "-")))))

      test(m"Deeper lens update with optic on JSON"):
        import dynamicAccess.dynamicJson
        val play2 = play.lens(_.opening.scenes(Prim).place = "-")
        play2.as[Play]
      . assert(_ == Play("Macbeth", Act(1, List(Scene(1, "-")))))

      val sketch = Play("Q", Act(1, List(Scene(1, "a"), Scene(2, "b"), Scene(3, "c")))).in[Json]

      test(m"Lens reads a field by name"):
        import dynamicAccess.dynamicJson
        summon["title" is Lens from Json onto Json](play).as[String]
      . assert(_ == "Macbeth")

      test(m"Lens.modify transforms a field through a function"):
        import dynamicAccess.dynamicJson
        val lens = summon["title" is Lens from Json onto Json]
        lens.modify(play)(json => (json.as[String]+"!").in[Json]).as[Play]
      . assert(_ == Play("Macbeth!", Act(1, List(Scene(1, "A heath")))))

      test(m"Each optic updates every array element"):
        import dynamicAccess.dynamicJson
        sketch.lens(_.opening.scenes(Each).place = "x").as[Play]
      . assert(_ == Play("Q", Act(1, List(Scene(1, "x"), Scene(2, "x"), Scene(3, "x")))))

      test(m"Filter optic updates only matching elements"):
        import dynamicAccess.dynamicJson
        sketch.lens(_.opening.scenes(Filter[Json](_.place.as[String] == "b")).place = "x").as[Play]
      . assert(_ == Play("Q", Act(1, List(Scene(1, "a"), Scene(2, "x"), Scene(3, "c")))))

      test(m"Setting an absent field inserts it"):
        import dynamicAccess.dynamicJson
        play.lens(_.extra = 9).selectDynamic("extra").as[Int]
      . assert(_ == 9)

    suite(m"Derived decoding of the tree"):
      test(m"Fields are found in any order"):
        t"""{"age": 50, "name": "Nym"}""".read[Json].as[Person]
      . assert(_ == Person(t"Nym", 50))

      test(m"Unknown keys among the fields are passed over"):
        t"""{"rank": 3, "name": "Nym", "sword": [1, {"x": null}], "age": 50, "last": true}"""
        . read[Json].as[Person]
      . assert(_ == Person(t"Nym", 50))

      test(m"The last of a duplicated key is the one decoded"):
        t"""{"name": "Nym", "name": "Pistol", "age": 50}""".read[Json].as[Person]
      . assert(_ == Person(t"Pistol", 50))

      test(m"A duplicated key does not stand in for a missing field"):
        capture[Json.Error](t"""{"name": "Nym", "name": "Pistol"}""".read[Json].as[Person])
      . assert(_.reason match
          case Json.Error.Reason.Absent => true
          case _                       => false)

      test(m"A key in another field's place is not taken for it"):
        t"""{"age": 50, "name": "Nym"}""".read[Json].as[WithDefault]
      . assert(_ == WithDefault(t"Nym", 50))

      test(m"A missing field takes its declared default"):
        t"""{"name": "Puck"}""".read[Json].as[WithDefault]
      . assert(_ == WithDefault(t"Puck", 18))

      test(m"A missing field with no default raises Absent"):
        capture[Json.Error](t"""{"age": 50}""".read[Json].as[Person])
      . assert(_.reason match
          case Json.Error.Reason.Absent => true
          case _                       => false)

      test(m"A default is evaluated for each value which needs it"):
        val decodable = summon[Cue is Json.Decodable]
        val absent = t"""{"act": 1}""".read[Json]
        val first = decodable.decoded(absent).line
        val second = decodable.decoded(absent).line
        second - first
      . assert(_ == 1)

      test(m"A default is not evaluated for a field which is present"):
        val decodable = summon[Cue is Json.Decodable]
        val before = Prompter.cues.get
        decodable.decoded(t"""{"act": 1, "line": 7}""".read[Json])
        Prompter.cues.get - before
      . assert(_ == 0)

      test(m"One instance decodes many values"):
        val decodable = summon[Person is Json.Decodable]

        List(t"""{"name": "Nym", "age": 50}""", t"""{"age": 4, "name": "Puck"}""").map: text =>
          decodable.decoded(text.read[Json])
      . assert(_ == List(Person(t"Nym", 50), Person(t"Puck", 4)))

      test(m"@name renames are read back from the tree"):
        t"""{"first_name": "Nym", "yob": 1599}""".read[Json].as[Renamed]
      . assert(_ == Renamed(t"Nym", 1599))

    suite(m"Recursive derivation tests"):
      val tree = Tree(t"root", List(Tree(t"a", Nil), Tree(t"b", List(Tree(t"c", Nil)))))

      val treeJson =
        t"""{"value":"root","children":[{"value":"a","children":[]},{"value":"b","children":[{"value":"c","children":[]}]}]}"""

      test(m"Derive and encode a tree recursive through a List"):
        tree.in[Json].show
      . assert(_ == treeJson)

      test(m"Derive and decode a tree recursive through a List"):
        treeJson.read[Json].as[Tree]
      . assert(_ == tree)

      test(m"Round-trip a directly-recursive type via Optional"):
        val value = TreeOpt(t"a", TreeOpt(t"b", Unset))
        value.in[Json].show.read[Json].as[TreeOpt]
      . assert(_ == TreeOpt(t"a", TreeOpt(t"b", Unset)))

      test(m"Round-trip recursion through a Map value"):
        val forest = Forest(Map(t"x" -> Tree(t"x", Nil), t"y" -> tree))
        forest.in[Json].show.read[Json].as[Forest]
      . assert(_ == Forest(Map(t"x" -> Tree(t"x", Nil), t"y" -> tree)))

      test(m"A generic product over a recursive type stays structurally derived"):
        Boxed(tree).in[Json].show.read[Json].as[Boxed[Tree]]
      . assert(_ == Boxed(tree))

      test(m"Summon a decoder for a collection of a recursive type at the top level"):
        summon[List[Tree] is Decodable in Json]
      . assert(_ != null)

    suite(m"Json construction"):
      test(m"Json.make with one field"):
        Json.make(name = t"Anna".in[Json]).show
      . assert(_ == t"""{"name":"Anna"}""")

      test(m"Json.make with multiple fields"):
        Json.make(a = 1.in[Json], b = t"two".in[Json], c = true.in[Json]).show
      . assert(_ == t"""{"a":1,"b":"two","c":true}""")

      test(m"Nested Json.make"):
        Json.make(outer = Json.make(inner = 1.in[Json])).show
      . assert(_ == t"""{"outer":{"inner":1}}""")

      test(m"Construct via Json.ast with a long"):
        Json.ast(Json.Ast(7L)).show
      . assert(_ == t"7")

      test(m"Construct via Json.ast with a string"):
        Json.ast(Json.Ast("hello")).show
      . assert(_ == t""""hello"""")

      test(m"Construct via Json.ast with a boolean"):
        Json.ast(Json.Ast(true)).show
      . assert(_ == t"true")

      test(m"Construct via Json.ast with null"):
        Json.ast(Json.Ast(Json.JsonNull)).show
      . assert(_ == t"null")

    suite(m"Json field/index access"):
      val obj = t"""{"name": "Percy", "age": 30}""".read[Json]
      val arr = t"[10, 20, 30]".read[Json]

      test(m"Apply a field name as Text"):
        obj(t"name").as[Text]
      . assert(_ == t"Percy")

      test(m"Apply a numeric field"):
        obj(t"age").as[Int]
      . assert(_ == 30)

      test(m"Access an array element by index"):
        arr(1).as[Int]
      . assert(_ == 20)

      test(m"Access first array element"):
        arr(0).as[Int]
      . assert(_ == 10)

      test(m"apply on existing field"):
        obj(t"name").as[Text]
      . assert(_ == t"Percy")

      test(m"apply on absent field returns absent Json"):
        obj(t"missing").as[Optional[Int]]
      . assert(_ == Unset)

      test(m"Access nested fields via apply"):
        val nested = t"""{"a": {"b": {"c": 42}}}""".read[Json]
        nested(t"a")(t"b")(t"c").as[Int]
      . assert(_ == 42)

      test(m"Access object then array element"):
        val mixed = t"""{"items": [1, 2, 3]}""".read[Json]
        mixed(t"items")(2).as[Int]
      . assert(_ == 3)

      test(m"Dynamic field access"):
        import dynamicAccess.dynamicJson
        val person = t"""{"name": "Hal"}""".read[Json]
        person.name.as[Text]
      . assert(_ == t"Hal")

      test(m"Dynamic indexed access of array field"):
        import dynamicAccess.dynamicJson
        val data = t"""{"nums": [4, 5, 6]}""".read[Json]
        data.nums(1).as[Int]
      . assert(_ == 5)

    suite(m"Json updates"):
      test(m"Add a field to an object via updateDynamic"):
        import dynamicAccess.dynamicJson
        val base = t"""{"x": 1}""".read[Json]
        val updated = base.y = 2
        updated.show
      . assert(_ == t"""{"x":1,"y":2}""")

      test(m"Replace a field via updateDynamic"):
        import dynamicAccess.dynamicJson
        val base = t"""{"x": 1, "y": 2}""".read[Json]
        val updated = base.x = 9
        updated.show
      . assert(_ == t"""{"x":9,"y":2}""")

      test(m"Update an array element"):
        import dynamicAccess.dynamicJson
        val arr = t"""[1, 2, 3]""".read[Json]
        val updated = arr(1) = 9
        updated.show
      . assert(_ == t"[1,9,3]")

      test(m"Set a field to a string"):
        import dynamicAccess.dynamicJson
        val base = t"""{"x": 1}""".read[Json]
        val updated = base.greeting = t"hi"
        updated.show
      . assert(_ == t"""{"x":1,"greeting":"hi"}""")

      test(m"Delete a field by assigning Unset"):
        import dynamicAccess.dynamicJson
        val base = t"""{"x": 1, "y": 2}""".read[Json]
        val updated = base.x = Unset
        updated.show
      . assert(_ == t"""{"y":2}""")

      test(m"Delete a field whose value is a nested object"):
        import dynamicAccess.dynamicJson
        val base = t"""{"x": {"k":1}, "y": 2}""".read[Json]
        val updated = base.x = Unset
        updated.show
      . assert(_ == t"""{"y":2}""")

      test(m"Deleting a missing field is a no-op"):
        import dynamicAccess.dynamicJson
        val base = t"""{"x": 1}""".read[Json]
        val updated = base.missing = Unset
        updated.show
      . assert(_ == t"""{"x":1}""")

    suite(m"Json equality and hashing"):
      test(m"Two equal JSON objects compare equal"):
        t"""{"x": 1}""".read[Json] == t"""{"x": 1}""".read[Json]
      . assert(identity)

      test(m"Two unequal JSON objects compare unequal"):
        t"""{"x": 1}""".read[Json] == t"""{"x": 2}""".read[Json]
      . assert(!_)

      test(m"Object equality is independent of field order"):
        t"""{"x": 1, "y": 2}""".read[Json] == t"""{"y": 2, "x": 1}""".read[Json]
      . assert(identity)

      test(m"Cross-type number equality (Long vs Double)"):
        t"5".read[Json] == t"5.0".read[Json]
      . assert(identity)

      test(m"Equal primitive JSON values have the same hash"):
        val discernible = summon[Json is Discernible]
        val a = discernible.hash(t"42".read[Json])
        val b = discernible.hash(t"42".read[Json])
        a == b
      . assert(identity)

      test(m"String JSON equality"):
        t""""abc"""".read[Json] == t""""abc"""".read[Json]
      . assert(identity)

      test(m"Different strings are unequal"):
        t""""abc"""".read[Json] == t""""xyz"""".read[Json]
      . assert(!_)

      test(m"Boolean equality"):
        t"true".read[Json] == t"true".read[Json]
      . assert(identity)

      test(m"Boolean inequality"):
        t"true".read[Json] == t"false".read[Json]
      . assert(!_)

      test(m"Equal arrays compare equal"):
        t"[1, 2, 3]".read[Json] == t"[1, 2, 3]".read[Json]
      . assert(identity)

      test(m"Different-length arrays are unequal"):
        t"[1, 2]".read[Json] == t"[1, 2, 3]".read[Json]
      . assert(!_)

      test(m"Json equals returns false against a non-Json value"):
        val json = t"1".read[Json]
        scala.Universal.equals(json, "string")
      . assert(!_)

    suite(m"Json.Ast type predicates"):
      test(m"isLong on a long literal"):
        Json.unseal(t"42".read[Json]).isLong
      . assert(identity)

      test(m"isDouble on a decimal literal"):
        Json.unseal(t"3.14".read[Json]).isDouble
      . assert(identity)

      test(m"isNumber on a long literal"):
        Json.unseal(t"42".read[Json]).isNumber
      . assert(identity)

      test(m"isNumber on a double literal"):
        Json.unseal(t"3.14".read[Json]).isNumber
      . assert(identity)

      test(m"isString on a string"):
        Json.unseal(t""""x"""".read[Json]).isString
      . assert(identity)

      test(m"isBoolean on true"):
        Json.unseal(t"true".read[Json]).isBoolean
      . assert(identity)

      test(m"isBoolean on false"):
        Json.unseal(t"false".read[Json]).isBoolean
      . assert(identity)

      test(m"isNull on null"):
        Json.unseal(t"null".read[Json]).isNull
      . assert(identity)

      test(m"isArray on an array"):
        Json.unseal(t"[]".read[Json]).isArray
      . assert(identity)

      test(m"isObject on an object"):
        Json.unseal(t"{}".read[Json]).isObject
      . assert(identity)

      test(m"isString is false for a number"):
        Json.unseal(t"1".read[Json]).isString
      . assert(!_)

      test(m"isLong is false for a string"):
        Json.unseal(t""""x"""".read[Json]).isLong
      . assert(!_)

      test(m"isAbsent on an absent value"):
        Json.unseal(Json.ast(Json.Ast(Unset))).isAbsent
      . assert(identity)

    suite(m"Json.Ast conversions"):
      test(m"Decode a Long from a number"):
        t"123".read[Json].as[Long]
      . assert(_ == 123L)

      test(m"Decode an Int from a fractional number truncates"):
        t"3.7".read[Json].as[Int]
      . assert(_ == 3)

      test(m"Decode a Double from a number"):
        t"3.14".read[Json].as[Double]
      . assert(_.coincides(3.14))

      test(m"Decode a Double from an integer"):
        t"5".read[Json].as[Double]
      . assert(_.coincides(5.0))

      test(m"The largest Double is the nearest to its digits"):
        java.lang.Double.doubleToLongBits(t"1.7976931348623157e308".read[Json].as[Double])
      . assert(_ == java.lang.Double.doubleToLongBits(java.lang.Double.parseDouble("1.7976931348623157e308")))

      test(m"The smallest Double is the nearest to its digits"):
        java.lang.Double.doubleToLongBits(t"4.9e-324".read[Json].as[Double])
      . assert(_ == java.lang.Double.doubleToLongBits(java.lang.Double.parseDouble("4.9e-324")))

      test(m"A power of ten beyond the exact range is the nearest to its digits"):
        java.lang.Double.doubleToLongBits(t"1e23".read[Json].as[Double])
      . assert(_ == java.lang.Double.doubleToLongBits(java.lang.Double.parseDouble("1e23")))

      test(m"A mantissa beyond 53 bits is the nearest to its digits"):
        java.lang.Double.doubleToLongBits(t"9007199254740993.0".read[Json].as[Double])
      . assert(_ == java.lang.Double.doubleToLongBits(java.lang.Double.parseDouble("9007199254740993.0")))

      test(m"Eighteen digits and a negative exponent is the nearest to its digits"):
        java.lang.Double.doubleToLongBits(t"123456789012345678e-5".read[Json].as[Double])
      . assert(_ == java.lang.Double.doubleToLongBits(java.lang.Double.parseDouble("123456789012345678e-5")))

      test(m"A small number with a long mantissa is the nearest to its digits"):
        java.lang.Double.doubleToLongBits(t"8.5412345678901234e-300".read[Json].as[Double])
      . assert(_ == java.lang.Double.doubleToLongBits(java.lang.Double.parseDouble("8.5412345678901234e-300")))

      test(m"A number which rounds to infinity is the nearest to its digits"):
        java.lang.Double.doubleToLongBits(t"1e400".read[Json].as[Double])
      . assert(_ == java.lang.Double.doubleToLongBits(java.lang.Double.parseDouble("1e400")))

      test(m"A number which rounds to zero is the nearest to its digits"):
        java.lang.Double.doubleToLongBits(t"1e-400".read[Json].as[Double])
      . assert(_ == java.lang.Double.doubleToLongBits(java.lang.Double.parseDouble("1e-400")))

      test(m"Decode a String"):
        t""""hello"""".read[Json].as[String]
      . assert(_ == "hello")

      test(m"Decode true as Boolean"):
        t"true".read[Json].as[Boolean]
      . assert(identity)

      test(m"Decode false as Boolean"):
        t"false".read[Json].as[Boolean]
      . assert(!_)

      test(m"Decode an array as a list"):
        t"[1, 2, 3]".read[Json].as[List[Int]].size
      . assert(_ == 3)

      test(m"Decode an object as a map"):
        t"""{"a": 1, "b": 2}""".read[Json].as[Map[Text, Int]].size
      . assert(_ == 2)

      test(m"Decode a map preserves keys"):
        t"""{"a": 1, "b": 2}""".read[Json].as[Map[Text, Int]].keys
      . assert(_ == Set(t"a", t"b"))

      test(m"Decode a map preserves values"):
        t"""{"a": 1, "b": 2}""".read[Json].as[Map[Text, Int]].values.to[Set]
      . assert(_ == Set(1, 2))

      test(m"primitive of a string is String"):
        Json.unseal(t""""x"""".read[Json]).primitive
      . assert(_ == Json.Primitive.String)

      test(m"primitive of a number is Number"):
        Json.unseal(t"7".read[Json]).primitive
      . assert(_ == Json.Primitive.Number)

      test(m"primitive of a boolean is Boolean"):
        Json.unseal(t"false".read[Json]).primitive
      . assert(_ == Json.Primitive.Boolean)

      test(m"primitive of an array is Array"):
        Json.unseal(t"[]".read[Json]).primitive
      . assert(_ == Json.Primitive.Array)

      test(m"primitive of an object is Object"):
        Json.unseal(t"{}".read[Json]).primitive
      . assert(_ == Json.Primitive.Object)

      test(m"primitive of null is Null"):
        Json.unseal(t"null".read[Json]).primitive
      . assert(_ == Json.Primitive.Null)

// A second suite object: the first grew past the JVM's constant-pool limit for one class
// (`Class too large: jacinta/Tests$`), so the direct-parsing, rendering, schema and
// interpolator suites live here. The split is by class file, not by subject.
object DirectTests extends Suite("json-direct", m"Jacinta direct parsing and format tests"):
  def run(): Unit =
    suite(m"Codec modes"):
      val cabal = Cabal(Noble(t"Brutus", 30), List(Noble(t"Cassius", 40), Noble(t"Casca", 50)))
      val tree = Tree(t"root", List(Tree(t"a", Nil), Tree(t"b", List(Tree(t"c", Nil)))))
      val ping = JPing(1, List(JPong(2, List(JPing(3, Nil))), JPong(4, Nil)))
      val treeOpt = TreeOpt(t"a", TreeOpt(t"b", Unset))
      val court = Court(List(Person(t"x", 1)), Person(t"y \"q\"\n", -2), None)
      val counts = Counts(Map(t"a" -> 1), t"tag")

      test(m"`codecs.direct` writes each record as `show` renders it"):
        import codecs.direct

        ( cabal.in[Text over Json], tree.in[Text over Json], ping.in[Text over Json],
          treeOpt.in[Text over Json], court.in[Text over Json], counts.in[Text over Json] )
      . assert(_ == (cabal.in[Json].show, tree.in[Json].show, ping.in[Json].show,
          treeOpt.in[Json].show, court.in[Json].show, counts.in[Json].show))

      test(m"`codecs.direct` reads each record back"):
        import codecs.direct

        ( cabal.in[Text over Json].read[Cabal in Json], tree.in[Text over Json].read[Tree in Json],
          ping.in[Text over Json].read[JPing in Json] )
      . assert(_ == (cabal, tree, ping))

      test(m"`codecs.direct` writes a record with no instance of its own directly"):
        import codecs.direct

        given nobleSeam: (Noble is Json.Encodable) =
          Json.Encodable(() => Morphology.Any)(_ => panic(m"encoded through its Encodable"))

        cabal.in[Text over Json]
      . assert(_ == t"""{"head":{"name":"Brutus","age":30},"members":[{"name":"Cassius","age":40},{"name":"Casca","age":50}]}""")

      test(m"`codecs.direct` writes bytes through the generated printer"):
        import codecs.direct
        import codepages.utf8Codepage
        cabal.in[Data over Json].read[Cabal in Json]
      . assert(_ == cabal)

      test(m"`codecs.direct` leaves a generic record on the derived path"):
        Boxed(7).in[Text over Json]
      . assert(_ == Boxed(7).in[Json].show)

      test(m"`codecs.direct` renders indented formatting through the tree"):
        import codecs.direct
        import formatting.indentedJsonFormatting
        (cabal.in[Text over Json], cabal.in[Json].show)
      . assert((direct, expected) => direct == expected)

      test(m"`codecs.derived` encodes even where a direct printer is in scope"):
        import codecs.derived

        given (Noble is Json.Printable) =
          Json.Printable.fromEncodable[Noble](_ => panic(m"printed directly"))

        Noble(t"Brutus", 30).in[Text over Json]
      . assert(_ == t"""{"name":"Brutus","age":30}""")

      test(m"`codecs.strict` writes and reads a record directly"):
        import codecs.strict

        given nobleSeam: (Noble is Json.Encodable) =
          Json.Encodable(() => Morphology.Any)(_ => panic(m"encoded through its Encodable"))

        cabal.in[Text over Json].read[Cabal in Json]
      . assert(_ == cabal)

      test(m"`codecs.strict` rejects a type with no direct codec"):
        val errors = demilitarize:
          import codecs.strict
          Boxed(7).in[Text over Json]

        errors.map(_.message.contains("has no direct codec"))
      . assert(_ == List(true))

      test(m"`derives Json.Direct` writes and reads without an import"):
        JDeclared(5, t"five").in[Text over Json].read[JDeclared in Json]
      . assert(_ == JDeclared(5, t"five"))

      test(m"a printed record is written in blocks as it is printed"):
        given Buffering:
          def capacity(substrate: Substrate): Int = 8
          def depth: Int = 2

        given (Tree is Json.Printable) = Inlinable.printable[Tree]
        val blocks = scala.collection.mutable.ListBuffer[Text]()
        Json.Printable.emit(tree, blocks += _)
        (blocks.length > 1, blocks.toList.join)
      . assert(_ == (true, tree.in[Json].show))

    suite(m"Direct parsing tests"):
      test(m"an inlined recursive type ties through its own nominal Parsable"):
        given (Tree is Json.Parsable) = Inlinable.parsable[Tree]
        val tree = Tree(t"root", List(Tree(t"a", Nil), Tree(t"b", List(Tree(t"c", Nil)))))
        tree.in[Json].show.read[Tree in Json]
      . assert(_ == Tree(t"root", List(Tree(t"a", Nil), Tree(t"b", List(Tree(t"c", Nil))))))

      test(m"`in[Text over Json]` writes what `read[T in Json]` reads"):
        val tree = Tree(t"root", List(Tree(t"a", Nil)))
        tree.in[Text over Json].read[Tree in Json]
      . assert(_ == Tree(t"root", List(Tree(t"a", Nil))))

      test(m"`in[Text over Json]` renders in the formatting in scope"):
        Tree(t"x", Nil).in[Text over Json]
      . assert(_ == Tree(t"x", Nil).in[Json].show)

      test(m"`in[Data over Json]` writes what `read[T in Json]` reads"):
        val tree = Tree(t"root", List(Tree(t"a", Nil)))
        tree.in[Data over Json].read[Tree in Json]
      . assert(_ == Tree(t"root", List(Tree(t"a", Nil))))

      test(m"an inlined Map field stays on the runtime seam"):
        given (Counts is Json.Parsable) = Inlinable.parsable[Counts]
        val counts = Counts(Map(t"a" -> 1, t"b" -> 2), t"tag")
        counts.in[Json].show.read[Counts in Json]
      . assert(_ == Counts(Map(t"a" -> 1, t"b" -> 2), t"tag"))

      test(m"an inlined parser reads a wide record, skipping keys that are nearly its fields"):
        given (Tally is Json.Parsable) = Inlinable.parsable[Tally]

        t"""{"fools": 8, "fool": 0, "ghosts": 7, "duels": 6, "duel": 0, "deaths": 5, "songs": 4,
            "lines": 3, "Lines": 0, "scenes": 2, "acts": 1, "actss": 0}""".read[Tally in Json]
      . assert(_ == Tally(1, 2, 3, 4, 5, 6, 7, 8))

      test(m"Read an Int directly"):
        t"42".read[Int in Json]
      . assert(_ == 42)

      test(m"Read a Long directly"):
        t"1234567890123".read[Long in Json]
      . assert(_ == 1234567890123L)

      test(m"Read a Double directly"):
        t"3.1415926".read[Double in Json]
      . assert(_.coincides(3.1415926))

      test(m"Read a Boolean directly"):
        t"true".read[Boolean in Json]
      . assert(identity)

      test(m"Read a Text directly"):
        t"\"hello world\"".read[Text in Json]
      . assert(_ == t"hello world")

      test(m"Read a string with escapes directly"):
        t"\"a\\nb\\u0041\"".read[Text in Json]
      . assert(_ == t"a\nbA")

      test(m"Read with surrounding whitespace"):
        t"  42  ".read[Int in Json]
      . assert(_ == 42)

      test(m"Direct number coercion matches the AST path"):
        t"3.9".read[Long in Json]
      . assert(_ == 3L)

      test(m"Read a Json value through the direct path"):
        t"""{"a": 1}""".read[Json in Json].as[Json]
      . assert: json =>
          import dynamicAccess.dynamicJson
          unsafely(json.a.as[Int]) == 1

      test(m"A hand-written Parsable reads an object without an AST"):
        given DirectPoint is Json.Parsable = Json.Parsable(Morphology.Any): reader =>
          reader.openObject()
          var x = 0
          var y = 0

          while
            reader.key().lay(false): key =>
              if key == t"x" then x = reader.int()
              else if key == t"y" then y = reader.int()
              else reader.skipValue()
              true
          do ()

          DirectPoint(x, y)

        t"""{"y": 3, "unknown": [1, {"a": false}], "x": 2}""".read[DirectPoint in Json]
      . assert(_ == DirectPoint(2, 3))

      test(m"Trailing content after a direct read raises Parse.Error"):
        capture[Parse.Error](t"42 true".read[Int in Json])
      . assert(_.issue match
          case Json.Ast.Issue.SpuriousContent(_) => true
          case _                                 => false)

      test(m"Type mismatch on a direct read raises Parse.Error"):
        capture[Parse.Error](t"\"abc\"".read[Int in Json])
      . assert(_.issue match
          case Json.Ast.Issue.ExpectedNumber('"') => true
          case _                                  => false)

      test(m"Malformed JSON on a direct read raises Parse.Error"):
        capture[Parse.Error](t"tru".read[Boolean in Json])
      . assert(_.issue match
          case Json.Ast.Issue.PrematureEnd | Json.Ast.Issue.ExpectedTrue => true
          case _                                                         => false)

    suite(m"Derived direct parsing tests"):
      given Person is Json.Parsable = Json.Parsable.derived
      given Court is Json.Parsable = Json.Parsable.derived
      given WithDefault is Json.Parsable = Json.Parsable.derived
      given Renamed is Json.Parsable = Json.Parsable.derived
      given CueOption is Json.Parsable = Json.Parsable.derived
      given CueOptional is Json.Parsable = Json.Parsable.derived
      given Play is Json.Parsable = Json.Parsable.derived
      given Tree is Json.Parsable = Json.Parsable.derived
      given TreeOpt is Json.Parsable = Json.Parsable.derived
      given Forest is Json.Parsable = Json.Parsable.derived
      given Empty is Json.Parsable = Json.Parsable.derived
      given NewCourt is Json.Parsable = Json.Parsable.derived
      given Status is Json.Parsable = Json.Parsable.derived
      given Boxed[Int] is Json.Parsable = Json.Parsable.derived

      // The acceptance criterion for derivation: the direct read must equal
      // the AST-path read, for the same input.
      inline def parity[value: Discernible](json: Text)
        ( using value is Json.Parsable, value is Json.Decodable )
      :   Boolean =
        json.read[value in Json] == json.read[Json].as[value]

      test(m"Derive a direct product parser"):
        t"""{"name": "Nym", "age": 50}""".read[Person in Json]
      . assert(_ == Person(t"Nym", 50))

      test(m"Derived parser accepts reordered fields"):
        t"""{"age": 50, "name": "Nym"}""".read[Person in Json]
      . assert(_ == Person(t"Nym", 50))

      test(m"Derived parser skips unknown fields, including nested ones"):
        t"""{"name": "Nym", "extra": {"deep": [1, {"x": null}]}, "age": 50}"""
        . read[Person in Json]
      . assert(_ == Person(t"Nym", 50))

      test(m"Duplicate keys are last-wins, as on the AST path"):
        parity[Person](t"""{"name": "Nym", "name": "Pistol", "age": 50}""")
      . assert(identity)

      test(m"A missing field takes the declared default"):
        t"""{"name": "Puck"}""".read[WithDefault in Json]
      . assert(_ == WithDefault(t"Puck", 18))

      test(m"A missing required field raises Json.Error Absent"):
        capture[Json.Error](t"""{"age": 50}""".read[Person in Json])
      . assert(_.reason match
          case Json.Error.Reason.Absent => true
          case _                       => false)

      test(m"@name renames apply to direct parsing"):
        parity[Renamed](t"""{"first_name": "Hal", "yob": 1386}""")
      . assert(identity)

      test(m"An absent Option field is None"):
        t"""{"act": 1}""".read[CueOption in Json]
      . assert(_ == CueOption(1, None))

      test(m"An Optional field reads null and absent as Unset, a value as itself"):
        ( t"""{"act": 1}""".read[CueOptional in Json],
          t"""{"act": 1, "scene": null}""".read[CueOptional in Json],
          t"""{"act": 1, "scene": 2}""".read[CueOptional in Json] )
      . assert(_ == (CueOptional(1, Unset), CueOptional(1, Unset), CueOptional(1, 2)))

      test(m"A direct parser reads a null Option field as None by default"):
        t"""{"act": 1, "scene": null}""".read[CueOption in Json]
      . assert(_ == CueOption(1, None))

      test(m"A direct parser raises Absent for an absent Optional field under strict absence"):
        import optionalityOptions.strictJsonAbsence
        given CueOptional is Json.Parsable = Json.Parsable.derived
        capture[Json.Error](t"""{"act": 1}""".read[CueOptional in Json]).reason
      . assert(_ == Json.Error.Reason.Absent)

      test(m"A direct parser rejects a null Optional field under strict nulls"):
        import optionalityOptions.strictJsonNulls
        given CueOptional is Json.Parsable = Json.Parsable.derived
        capture[Parse.Error](t"""{"act": 1, "scene": null}""".read[CueOptional in Json])
      . assert(_.issue match
          case Json.Ast.Issue.ExpectedNumber(_) => true
          case _                                => false)

      test(m"A direct parser skips a wrong-kinded Optional field under lenient faults"):
        import optionalityOptions.lenientJsonFaults
        given CueOptional is Json.Parsable = Json.Parsable.derived
        t"""{"act": 1, "scene": {"deep": [1, 2]}, "z": 3}""".read[CueOptional in Json]
      . assert(_ == CueOptional(1, Unset))

      test(m"A direct parser skips a wrong-kinded Option field under lenient faults"):
        import optionalityOptions.lenientJsonFaults
        given CueOption is Json.Parsable = Json.Parsable.derived
        t"""{"act": 1, "scene": "two"}""".read[CueOption in Json]
      . assert(_ == CueOption(1, None))

      test(m"Nested products and collections parse directly"):
        val json = t"""{"title": "Macbeth", "opening": {"number": 1, "scenes":
            [{"number": 1, "place": "A heath"}, {"number": 2, "place": "A camp"}]}}"""

        json.read[Play in Json]
      . assert(_ == Play("Macbeth", Act(1, List(Scene(1, "A heath"), Scene(2, "A camp")))))

      test(m"A full record round-trips equally on both paths"):
        val json = t"""{"lords": [{"name": "Kent", "age": 48}, {"name": "Edgar", "age":
            30}], "king": {"name": "Lear", "age": 80}, "heir": {"name": "Regan", "age":
            20}}"""

        parity[Court](json)
      . assert(identity)

      test(m"Recursive types parse directly"):
        parity[Tree](t"""{"value": "a", "children": [{"value": "b", "children": []}]}""")
      . assert(identity)

      test(m"Recursion through an Optional parses directly"):
        parity[TreeOpt](t"""{"value": "a", "child": {"value": "b"}}""")
      . assert(identity)

      test(m"Recursion through a Map parses directly"):
        parity[Forest](t"""{"trees": {"oak": {"value": "a", "children": []}}}""")
      . assert(identity)

      test(m"An empty case class parses from an object with spurious fields"):
        t"""{"whatever": 42}""".read[Empty in Json]
      . assert(_ == Empty())

      test(m"A generic product parses directly"):
        t"""{"value": 42}""".read[Boxed[Int] in Json]
      . assert(_ == Boxed(42))

      test(m"A sum dispatches by discriminator, anywhere in the object"):
        parity[Status](t"""{"since": 2020, "kind": "ok"}""")
      . assert(identity)

      test(m"A collection of a derived sum parses equally on both paths"):
        val json = t"""{"members": [{"person": {"name": "Regan", "age": 20}, "kind": "Heir"},
            {"person": {"name": "Lear", "age": 80}, "kind": "King"}]}"""

        parity[NewCourt](json)
      . assert(identity)

      test(m"A top-level collection of an opted-in element reads directly"):
        t"""[{"name": "Nym", "age": 50}, {"name": "Pistol", "age": 60}]"""
        . read[List[Person] in Json]
      . assert(_ == List(Person(t"Nym", 50), Person(t"Pistol", 60)))

      test(m"A mistyped directly-parsed field raises Parse.Error"):
        // On the AST path this is a `Json.Error`; token-level readers report
        // type mismatches as parse errors, with source positions.
        capture[Parse.Error](t"""{"name": "Nym", "age": "x"}""".read[Person in Json])
      . assert(_.issue match
          case Json.Ast.Issue.ExpectedNumber('"') => true
          case _                                  => false)

      test(m"A whole Data block reads directly, without stream plumbing"):
        t"""{"name": "Nym", "age": 50}""".in[Data].read[Person in Json]
      . assert(_ == Person(t"Nym", 50))

      test(m"An 18-digit-plus integer falls back to the general number path"):
        parity[Person](t"""{"name": "Old", "age": 99999999999999999999}""")
      . assert(identity)

      test(m"A leading zero raises the same issue on both paths"):
        val direct = capture[Parse.Error](t"""{"name": "Nym", "age": 0123}""".read[Person in Json])
        val ast = capture[Parse.Error](t"""{"name": "Nym", "age": 0123}""".read[Json])
        // The issue's type depends on the format, so the two are compared by their descriptions.
        (direct.issue.describe, ast.issue.describe)
      . assert: (directIssue, astIssue) =>
          directIssue == astIssue

      test(m"A negative integer reads on the fast path"):
        t"""{"name": "Nym", "age": -3}""".read[Person in Json]
      . assert(_ == Person(t"Nym", -3))

      test(m"Malformed content inside a skipped field raises Parse.Error"):
        capture[Parse.Error](t"""{"name": "Nym", "junk": {"x": }, "age": 50}""".read[Person in Json])
      . assert(_.issue match
          case Json.Ast.Issue.ExpectedSomeValue(_) => true
          case _                                   => false)

      test(m"Deeply nested skipped values are scanned correctly"):
        t"""{"junk": [[[{"a": [1, {"b": "x\\n"}, null, true]}]]], "name": "Nym", "age": 50}"""
        . read[Person in Json]
      . assert(_ == Person(t"Nym", 50))

      test(m"A custom Decodable beats derivation via fromDecodable"):
        // The documented escape hatch for a type whose hand-written decoder
        // must win over structural derivation.
        val decodable: Noble is Json.Decodable =
          Json.Decodable(Morphology.Str): json =>
            unsafely(Noble(json.root.string, 0))

        given Noble is Json.Parsable = Json.Parsable.fromDecodable(decodable)

        t"""\"Sly\"""".read[Noble in Json]
      . assert(_ == Noble(t"Sly", 0))

    suite(m"Staged direct parsing tests"):
      given Person is Json.Parsable = Json.Parsable.staged
      given Court is Json.Parsable = Json.Parsable.staged
      given WithDefault is Json.Parsable = Json.Parsable.staged
      given Renamed is Json.Parsable = Json.Parsable.staged
      given CueOptional is Json.Parsable = Json.Parsable.staged
      given Tree is Json.Parsable = Json.Parsable.staged
      given Boxed[Int] is Json.Parsable = Json.Parsable.staged
      given Tally is Json.Parsable = Json.Parsable.staged

      inline def agree[record: Discernible](json: Text)
        ( using record is Json.Parsable, record is Json.Decodable )
      :   Boolean =
        json.read[record in Json] == json.read[Json].as[record]

      test(m"An array evaluates its element parser once, not per element"):
        // The element parser arrives by name; were it re-evaluated per element, an inline
        // derivation in that position would rebuild a whole parser for every element.
        val evaluations = java.util.concurrent.atomic.AtomicInteger(0)

        given scala.collection.immutable.List[Person] is Json.Parsable =
          Json.Parsable.iterable[scala.collection.immutable.List, Person]:
            evaluations.incrementAndGet()
            summon[Person is Json.Parsable]

        t"""[{"name":"Nym","age":50},{"name":"Pistol","age":30},{"name":"Bardolph","age":40}]"""
        . read[scala.collection.immutable.List[Person] in Json]

        evaluations.get
      . assert(_ == 1)

      test(m"A staged parser reads a simple record"):
        t"""{"name": "Nym", "age": 50}""".read[Person in Json]
      . assert(_ == Person(t"Nym", 50))

      test(m"A staged parser accepts reordered and unknown fields"):
        t"""{"extra": [{}], "age": 50, "name": "Nym"}""".read[Person in Json]
      . assert(_ == Person(t"Nym", 50))

      test(m"A staged parser takes declared defaults"):
        t"""{"name": "Puck"}""".read[WithDefault in Json]
      . assert(_ == WithDefault(t"Puck", 18))

      test(m"A staged parser raises Absent for missing required fields"):
        capture[Json.Error](t"""{"age": 50}""".read[Person in Json]).reason
      . assert(_ == Json.Error.Reason.Absent)

      test(m"A staged parser honors @name renames"):
        agree[Renamed](t"""{"first_name": "Hal", "yob": 1386}""")
      . assert(identity)

      test(m"A staged parser handles Optional null-vs-absent"):
        ( t"""{"act": 1}""".read[CueOptional in Json],
          t"""{"act": 1, "scene": null}""".read[CueOptional in Json],
          t"""{"act": 1, "scene": 2}""".read[CueOptional in Json] )
      . assert(_ == (CueOptional(1, Unset), CueOptional(1, Unset), CueOptional(1, 2)))

      test(m"A staged parser reads a wide record in any order"):
        t"""{"fools": 8, "ghosts": 7, "duels": 6, "deaths": 5, "songs": 4, "lines": 3,
            "scenes": 2, "acts": 1}""".read[Tally in Json]
      . assert(_ == Tally(1, 2, 3, 4, 5, 6, 7, 8))

      test(m"A staged parser of a wide record skips keys that are nearly its fields"):
        t"""{"act": 0, "acts": 1, "actss": 0, "scenes": 2, "Scenes": 0, "lines": 3, "line": 0,
            "songs": 4, "": 0, "deaths": 5, "deathsdeathsdeaths": 0, "duels": 6, "ghosts": 7,
            "ghost": {"fools": 9}, "fools": 8, "sloof": 0}""".read[Tally in Json]
      . assert(_ == Tally(1, 2, 3, 4, 5, 6, 7, 8))

      test(m"A staged parser of a wide record agrees with the AST path"):
        agree[Tally]
          ( t"""{"songs": 4, "acts": 1, "fools": 8, "extra": true, "lines": 3, "scenes": 2,
                "deaths": 5, "ghosts": 7, "duels": 6}""" )
      . assert(identity)

      test(m"A staged parser raises Absent for an absent Optional field under strict absence"):
        import optionalityOptions.strictJsonAbsence
        given CueOptional is Json.Parsable = Json.Parsable.staged
        capture[Json.Error](t"""{"act": 1}""".read[CueOptional in Json]).reason
      . assert(_ == Json.Error.Reason.Absent)

      test(m"A staged parser skips a wrong-kinded Optional field under lenient faults"):
        import optionalityOptions.lenientJsonFaults
        given CueOptional is Json.Parsable = Json.Parsable.staged
        t"""{"act": 1, "scene": "two"}""".read[CueOptional in Json]
      . assert(_ == CueOptional(1, Unset))

      test(m"A staged parser reads collection and option fields"):
        val json = t"""{"lords": [{"name": "Kent", "age": 48}], "king":
            {"name": "Lear", "age": 80}, "heir": {"name": "Regan", "age": 20}}"""

        agree[Court](json)
      . assert(identity)

      test(m"A staged parser handles recursive types"):
        agree[Tree](t"""{"value": "a", "children": [{"value": "b", "children": []}]}""")
      . assert(identity)

      test(m"A staged parser handles generic products"):
        t"""{"value": 42}""".read[Boxed[Int] in Json]
      . assert(_ == Boxed(42))

      test(m"A staged parser is last-wins for duplicate keys"):
        agree[Person](t"""{"name": "Nym", "name": "Pistol", "age": 50}""")
      . assert(identity)

      test(m"A staged parser rejects mistyped fields with Parse.Error"):
        capture[Parse.Error](t"""{"name": "Nym", "age": "x"}""".read[Person in Json])
      . assert(_.issue match
          case Json.Ast.Issue.ExpectedNumber('"') => true
          case _                                  => false)

      test(m"A staged sum parser dispatches on the discriminator field"):
        given Shape.Circle is Json.Parsable = Json.Parsable.staged
        given Shape.Square is Json.Parsable = Json.Parsable.staged
        given Shape is Json.Parsable = Json.Parsable.staged

        ( t"""{"radius": 2.5, "kind": "Circle"}""".read[Shape in Json],
          t"""{"kind": "Square", "side": 3.0}""".read[Shape in Json] )
      . assert(_ == (Shape.Circle(2.5), Shape.Square(3.0)))

      test(m"A staged sum parser agrees with the AST path"):
        given Shape.Circle is Json.Parsable = Json.Parsable.staged
        given Shape.Square is Json.Parsable = Json.Parsable.staged
        given Shape is Json.Parsable = Json.Parsable.staged
        agree[Shape](t"""{"radius": 2.5, "kind": "Circle"}""")
      . assert(identity)

      test(m"A staged sum parser raises Absent for a missing discriminator"):
        given Shape is Json.Parsable = Json.Parsable.staged
        capture[Json.Error](t"""{"radius": 2.5}""".read[Shape in Json]).reason
      . assert(_ == Json.Error.Reason.Absent)

      test(m"A staged sum parser raises Variant.Error for an unknown tag"):
        given Shape is Json.Parsable = Json.Parsable.staged
        capture[Variant.Error](t"""{"radius": 2.5, "kind": "Blob"}""".read[Shape in Json])
        . inputLabel
      . assert(_ == t"Blob")

      test(m"A staged sum parser honors variant renames"):
        given Status.Active is Json.Parsable = Json.Parsable.staged
        given Status is Json.Parsable = Json.Parsable.staged
        t"""{"since": 3, "kind": "ok"}""".read[Status in Json]
      . assert(_ == Status.Active(3))

    suite(m"Sum encoding tests"):
      test(m"Wrapper encoding writes a single-key object"):
        given Shape is Discriminable in Json = Json.DiscriminantWrapper()
        (Shape.Circle(1.0): Shape).in[Json].show
      . assert(_ == t"""{"Circle":{"radius":1.0}}""")

      test(m"Wrapper encoding decodes via the AST"):
        given Shape is Discriminable in Json = Json.DiscriminantWrapper()
        t"""{"Circle": {"radius": 2.5}}""".read[Json].as[Shape]
      . assert(_ == Shape.Circle(2.5))

      test(m"Wrapper encoding parses directly"):
        given Shape is Discriminable in Json = Json.DiscriminantWrapper()
        given Shape is Json.Parsable = Json.Parsable.derived
        t"""{"Circle": {"radius": 2.5}}""".read[Shape in Json]
      . assert(_ == Shape.Circle(2.5))

      test(m"A multi-key wrapper raises Json.Error Absent on both paths"):
        given Shape is Discriminable in Json = Json.DiscriminantWrapper()
        given Shape is Json.Parsable = Json.Parsable.derived
        val json = t"""{"Circle": {"radius": 1.0}, "junk": 1}"""

        ( capture[Json.Error](json.read[Shape in Json]).reason,
          capture[Json.Error](json.read[Json].as[Shape]).reason )
      . assert(_ == (Json.Error.Reason.Absent, Json.Error.Reason.Absent))

      test(m"Envelope encoding writes tag and value fields"):
        given Shape is Discriminable in Json = Json.DiscriminantEnvelope(t"type", t"value")
        (Shape.Square(2.0): Shape).in[Json].show
      . assert(_ == t"""{"type":"Square","value":{"side":2.0}}""")

      test(m"Envelope encoding decodes via the AST"):
        given Shape is Discriminable in Json = Json.DiscriminantEnvelope(t"type", t"value")
        t"""{"type": "Square", "value": {"side": 3.0}}""".read[Json].as[Shape]
      . assert(_ == Shape.Square(3.0))

      test(m"Envelope encoding parses directly, tag first"):
        given Shape is Discriminable in Json = Json.DiscriminantEnvelope(t"type", t"value")
        given Shape is Json.Parsable = Json.Parsable.derived
        t"""{"type": "Square", "value": {"side": 3.0}}""".read[Shape in Json]
      . assert(_ == Shape.Square(3.0))

      test(m"Envelope encoding parses directly, tag last"):
        given Shape is Discriminable in Json = Json.DiscriminantEnvelope(t"type", t"value")
        given Shape is Json.Parsable = Json.Parsable.derived
        t"""{"value": {"side": 3.0}, "type": "Square"}""".read[Shape in Json]
      . assert(_ == Shape.Square(3.0))

      test(m"Envelope encoding decodes via the AST, tag last"):
        given Shape is Discriminable in Json = Json.DiscriminantEnvelope(t"type", t"value")
        t"""{"value": {"side": 3.0}, "type": "Square"}""".read[Json].as[Shape]
      . assert(_ == Shape.Square(3.0))

      test(m"An internal-field sum parses directly with the tag anywhere"):
        given Status is Json.Parsable = Json.Parsable.derived
        t"""{"since": 2020, "kind": "ok"}""".read[Status in Json]
      . assert(_ == Status.Active(2020))

      test(m"An internal-field sum with a missing tag raises Absent directly"):
        given Status is Json.Parsable = Json.Parsable.derived
        capture[Json.Error](t"""{"since": 2020}""".read[Status in Json]).reason
      . assert(_ == Json.Error.Reason.Absent)

      test(m"A custom Discriminable falls back to the AST bridge"):
        given Shape is Discriminable in Json = new Discriminable:
          type Form = Json
          type Self = Shape
          def rewrite(kind: Text, json: Json): Json = Json.DiscriminantWrapper[Shape]().rewrite(kind, json)
          def discriminate(json: Json): Optional[Text] = Json.DiscriminantWrapper[Shape]().discriminate(json)
          def variant(json: Json): Json = Json.DiscriminantWrapper[Shape]().variant(json)

        given Shape is Json.Parsable = Json.Parsable.derived
        t"""{"Circle": {"radius": 4.5}}""".read[Shape in Json]
      . assert(_ == Shape.Circle(4.5))

    suite(m"Json error handling"):
      test(m"Decode wrong type raises Json.Error NotType"):
        capture[Json.Error](t""""abc"""".read[Json].as[Int])
      . assert(_.reason match
          case Json.Error.Reason.NotType(_, _) => true
          case _                              => false)

      test(m"Decode missing required field raises Json.Error"):
        capture[Json.Error](t"""{}""".read[Json].as[Sonnet])
      . assert(_.reason match
          case Json.Error.Reason.Absent => true
          case _                       => false)

      test(m"Asking for a string when JSON is a number raises NotType"):
        capture[Json.Error](t"42".read[Json].as[Text])
      . assert(_.reason match
          case Json.Error.Reason.NotType(_, Json.Primitive.String) => true
          case _                                                  => false)

      test(m"Asking for a boolean when JSON is null raises Absent or NotType"):
        capture[Json.Error](t"null".read[Json].as[Boolean])
      . assert(_.reason match
          case Json.Error.Reason.NotType(Json.Primitive.Null, _) => true
          case _                                                => false)

      test(m"NotType reason is communicable"):
        Json.Error(Json.Error.Reason.NotType(Json.Primitive.String, Json.Primitive.Number)).message
      . assert(_.text.s.contains("could not access"))

    suite(m"Json printing"):
      test(m"Minimal printer omits whitespace"):
        import formatting.compactJsonFormatting
        Json.make(a = 1.in[Json], b = 2.in[Json]).show
      . assert(_ == t"""{"a":1,"b":2}""")

      test(m"Indented printer adds whitespace"):
        import formatting.indentedJsonFormatting
        val printed = Json.make(a = 1.in[Json], b = 2.in[Json]).show
        printed.contains(t"\n")
      . assert(identity)

      test(m"Indented printer pretty-prints arrays"):
        import formatting.indentedJsonFormatting
        val printed = (List(1, 2, 3): List[Int]).in[Json].show
        printed.contains(t"\n")
      . assert(identity)

      test(m"emit streams exactly the text show renders"):
        import formatting.indentedJsonFormatting
        val json = Json.make(a = 1.in[Json], b = (List(t"x", t"y"): List[Text]).in[Json], c = t"q\"\n".in[Json])
        supervise(Json.emit(json).to[List].join) == json.show
      . assert(identity)

      test(m"the push form of emit delivers exactly the text show renders"):
        import formatting.indentedJsonFormatting
        val json = Json.make(a = 1.in[Json], b = (List(t"x", t"y"): List[Text]).in[Json], c = t"q\"\n".in[Json])
        val builder = new StringBuilder()
        Json.emit[Text](json, chunk => builder.append(chunk.s))
        Universal.toString(builder).tt == json.show
      . assert(identity)

      test(m"the push form of emit delivers a large document in more than one chunk"):
        import formatting.compactJsonFormatting
        val json = t"[${(0 until 20000).mkString(",")}]".read[Json]
        var chunks = 0
        Json.emit[Text](json, _ => chunks += 1)
        chunks
      . assert(_ > 1)

      test(m"emit as UTF-8 bytes matches the encoded text, including non-ASCII"):
        import formatting.compactJsonFormatting
        val json = Json.make(name = t"Cæsar ☃ 😀".in[Json], n = 42.in[Json])
        val out = new java.io.ByteArrayOutputStream()
        Json.emit[Data](json, chunk => out.write(Universal.cast[scala.Array[Byte]](chunk)))
        java.util.Arrays.equals(out.toByteArray, json.show.s.getBytes("UTF-8"))
      . assert(identity)

      test(m"lend hands out borrowed blocks whose bytes equal the encoded text"):
        import formatting.compactJsonFormatting
        val json = Json.make(name = t"Cæsar ☃ 😀".in[Json], n = 42.in[Json], big = t"[${(0 until 3000).mkString(",")}]".read[Json])
        val out = new java.io.ByteArrayOutputStream()
        var blocks = 0

        Json.lend(json): region =>
          interval =>
            val extent: Interval = interval
            blocks += 1
            out.write(unsafely(Universal.cast[scala.Array[Byte]](region.unsafeRaw)), extent.start.n0, extent.size)

        blocks > 1 && java.util.Arrays.equals(out.toByteArray, json.show.s.getBytes("UTF-8"))
      . assert(identity)

      test(m"the byte form renders every BCD number form as show does"):
        import formatting.compactJsonFormatting
        val json = t"""{"a":[1,-2,0.5,1e3,2.5e-7,-0.001],"b":12345678901234567890,"c":[0.25,100,3e2],"d":123456789012345678901234567890.5}""".read[Json]
        val out = new java.io.ByteArrayOutputStream()
        Json.emit[Data](json, chunk => out.write(Universal.cast[scala.Array[Byte]](chunk)))
        String(out.toByteArray, "UTF-8").tt == json.show
      . assert(identity)

      test(m"emit as UTF-8 bytes of a large document arrives in more than one chunk"):
        import formatting.compactJsonFormatting
        val json = t"[${(0 until 20000).mkString(",")}]".read[Json]
        var chunks = 0
        Json.emit[Data](json, _ => chunks += 1)
        chunks
      . assert(_ > 1)

      test(m"emit of a large document arrives in more than one chunk"):
        import formatting.compactJsonFormatting
        val json = t"[${(0 until 20000).mkString(",")}]".read[Json]
        supervise(Json.emit(json).size)
      . assert(_ > 1)

    suite(m"Discriminator strategies"):
      test(m"Discriminate by 'kind' (default in this file)"):
        val s: Shape = Shape.Circle(1.0)
        s.in[Json].show
      . assert(_ == t"""{"radius":1.0,"kind":"Circle"}""")

      test(m"Decode disjunction by 'kind'"):
        val s: Shape = Shape.Square(2.0)
        s.in[Json].as[Shape]
      . assert(_ == Shape.Square(2.0))

      test(m"@name renames a variant's discriminator"):
        (Status.Active(5): Status).in[Json].show
      . assert(_ == t"""{"since":5,"kind":"ok"}""")

      test(m"@name variants round-trip"):
        List(Status.Active(5), Status.Removed(9), Status.Pending(1)).map(_.in[Json].as[Status])
      . assert(_ == List(Status.Active(5), Status.Removed(9), Status.Pending(1)))

      locally:
        import discriminables.jsonByTypeDiscriminable

        test(m"Discriminate by 'type'"):
          val a: Animal = Animal.Dog(t"Crab")
          a.in[Json].show
        . assert(_ == t"""{"name":"Crab","type":"Dog"}""")

        test(m"Decode disjunction by 'type'"):
          val a: Animal = Animal.Cat(t"Graymalkin")
          a.in[Json].as[Animal]
        . assert(_ == Animal.Cat(t"Graymalkin"))

    suite(m"JsonPointer tests"):
      test(m"Empty pointer encodes with #"):
        JsonPointer().encode.contains(t"#")
      . assert(identity)

      test(m"Pointer with one segment includes the segment"):
        JsonPointer()(t"verona").encode.contains(t"verona")
      . assert(identity)

      test(m"Pointer with multiple segments includes all"):
        val p = JsonPointer()(t"a")(t"b")(t"c").encode
        p.contains(t"a") && p.contains(t"b") && p.contains(t"c")
      . assert(identity)

      test(m"Pointer escapes ~ as ~0 in segment"):
        val p = JsonPointer()(t"a~b").encode
        p.contains(t"~0")
      . assert(identity)

      test(m"Pointer escapes / as ~1 in segment"):
        val p = JsonPointer()(t"a/b").encode
        p.contains(t"~1")
      . assert(identity)

      test(m"Pointer with ordinal segment encodes the index"):
        val p = JsonPointer()(Prim).encode
        p.contains(t"0")
      . assert(identity)

    suite(m"Time encodables/decodables"):
      import encodables.instantJsonEncodable
      import encodables.durationJsonEncodable
      import decodables.instantJsonDecodable
      import decodables.durationJsonDecodable
      import aviation.*
      import chronometries.unixChronometry

      test(m"Encode an Instant as a Long"):
        Instant(1700000000000L).in[Json].show
      . assert(_ == t"1700000000000")

      test(m"Decode an Instant from a Long"):
        t"1700000000000".read[Json].as[Instant over Unix].long
      . assert(_ == 1700000000000L)

      test(m"Round-trip an Instant"):
        Instant(1234567890L).in[Json].as[Instant over Unix].long
      . assert(_ == 1234567890L)

      test(m"Encode a Duration as a Long of milliseconds"):
        Duration(5000L).in[Json].show
      . assert(_ == t"5000")

      test(m"Decode a Duration from a Long of milliseconds"):
        t"5000".read[Json].as[Duration].value
      . assert(_.coincides(5.0))

      test(m"Round-trip a Duration"):
        Duration(60_000L).in[Json].as[Duration].value
      . assert(_.coincides(60.0))

    suite(m"JsonSchema tests"):
      test(m"Schematic for Int yields an Integer schema"):
        infer[Int is Schematic over JsonSchema].schema()
      . assert(_ == JsonSchema.Integer())

      test(m"Schematic for Long yields an Integer schema"):
        infer[Long is Schematic over JsonSchema].schema()
      . assert(_ == JsonSchema.Integer())

      test(m"Schematic for Text yields a String schema"):
        infer[Text is Schematic over JsonSchema].schema()
      . assert(_ == JsonSchema.String())

      test(m"Schematic for Double yields a Number schema"):
        infer[Double is Schematic over JsonSchema].schema()
      . assert(_ == JsonSchema.Number())

      test(m"Schematic for Boolean yields a Boolean schema"):
        infer[Boolean is Schematic over JsonSchema].schema()
      . assert(_ == JsonSchema.Boolean())

      test(m"Schematic for Optional[Int] is an optional Integer"):
        infer[Optional[Int] is Schematic over JsonSchema].schema()
      . assert:
          case s: JsonSchema.Integer => s.optional
          case _                     => false

      test(m"Schematic for List[Int] is an Array of Integers"):
        infer[List[Int] is Schematic over JsonSchema].schema()
      . assert:
          case JsonSchema.Array(_, _: JsonSchema.Integer, _, _, _, _, _) => true
          case _                                                          => false

      test(m"Schematic for Set[Text] is an Array of Strings"):
        infer[Set[Text] is Schematic over JsonSchema].schema()
      . assert:
          case JsonSchema.Array(_, _: JsonSchema.String, _, _, _, _, _) => true
          case _                                                         => false

      test(m"Schematic for Map[Text, Int] is an object with additionalProperties"):
        infer[Map[Text, Int] is Schematic over JsonSchema].schema()
      . assert:
          case s: JsonSchema.Object => s.additionalProperties
          case _                    => false

      test(m"Derived schema for a case class is an Object"):
        JsonSchema.derived[Song].schema()
      . assert:
          case _: JsonSchema.Object => true
          case _                    => false

      test(m"Derived schema for a case class lists fields as properties"):
        JsonSchema.derived[Song].schema() match
          case obj: JsonSchema.Object => obj.properties.keys
          case _                      => Set.empty[Text]
      . assert(_ == Set(t"number", t"title"))

      test(m"Derived schema marks all fields required when none optional"):
        JsonSchema.derived[Song].schema() match
          case obj: JsonSchema.Object => obj.required.let(_.to[Set]).or(Set[Text]())
          case _                      => Set[Text]()
      . assert(_ == Set(t"number", t"title"))

      test(m"Derived schema omits optional fields from required"):
        JsonSchema.derived[SongOpt].schema() match
          case obj: JsonSchema.Object => obj.required.let(_.to[Set]).or(Set[Text]())
          case _                      => Set[Text]()
      . assert(_ == Set(t"number"))

      test(m"Derived schema for sum type uses oneOf"):
        JsonSchema.derived[Choice].schema() match
          case obj: JsonSchema.Object => obj.oneOf.let(_.size).or(0)
          case _                      => 0
      . assert(_ == 2)

      test(m"@memo annotation sets a description on a field"):
        JsonSchema.derived[Marked].schema() match
          case obj: JsonSchema.Object => obj.properties(t"n").let(_.description).or(t"")
          case _                      => t""
      . assert(_ == t"the count")

      test(m"description_= sets the description on a String schema"):
        val schema = JsonSchema.String().`description_=`(t"a name")
        schema.description
      . assert(_ == t"a name")

      test(m"description_= sets the description on an Integer schema"):
        val schema = JsonSchema.Integer().`description_=`(t"a count")
        schema.description
      . assert(_ == t"a count")

      test(m"JsonSchema serializes a String schema with type field"):
        val s: JsonSchema = JsonSchema.String()
        s.in[Json].show.contains(t""""type":"string"""")
      . assert(identity)

      test(m"JsonSchema serializes an Integer schema with type field"):
        val s: JsonSchema = JsonSchema.Integer()
        s.in[Json].show.contains(t""""type":"integer"""")
      . assert(identity)

      test(m"JsonSchema serializes a Boolean schema with type field"):
        val s: JsonSchema = JsonSchema.Boolean()
        s.in[Json].show.contains(t""""type":"boolean"""")
      . assert(identity)

      test(m"JsonSchema serializes a Null schema with type field"):
        val s: JsonSchema = JsonSchema.Null()
        s.in[Json].show.contains(t""""type":"null"""")
      . assert(identity)

      test(m"JsonSchema serializes an Object schema with type field"):
        val s: JsonSchema = JsonSchema.Object()
        s.in[Json].show.contains(t""""type":"object"""")
      . assert(identity)

      test(m"JsonSchema Format encodes as kebab case"):
        JsonSchema.Format.DateTime.encode
      . assert(_ == t"date-time")

      test(m"JsonSchema Format decodes from kebab case"):
        t"date-time".as[JsonSchema.Format]
      . assert(_ == JsonSchema.Format.DateTime)

      test(m"JsonSchema Format roundtrips Email"):
        JsonSchema.Format.Email.encode.as[JsonSchema.Format]
      . assert(_ == JsonSchema.Format.Email)

      test(m"an unregistered format decodes as Other"):
        t"snowflake".as[JsonSchema.Format]
      . assert(_ == JsonSchema.Format.Other(t"snowflake"))

      test(m"OpenAPI's integer formats decode"):
        t"int64".as[JsonSchema.Format]
      . assert(_ == JsonSchema.Format.Int64)

      test(m"a nullable type array reads as an optional schema"):
        t"""{"type": ["string", "null"]}""".as[Json].as[JsonSchema]
      . assert(_ == JsonSchema.String(optional = true))

      test(m"a boolean exclusiveMinimum qualifies the minimum"):
        t"""{"type": "number", "minimum": 3, "exclusiveMinimum": true}""".as[Json].as[JsonSchema]
      . assert(_ == JsonSchema.Number(minimum = Unset, exclusiveMinimum = 3.0))

      test(m"a schema-valued additionalProperties is kept"):
        t"""{"type": "object", "additionalProperties": {"type": "string"}}""".as[Json].as[JsonSchema]
      . assert(_ == JsonSchema.Object(additionalProperties = true, additionalSchema = JsonSchema.String()))

      test(m"an int64 bound survives, with its format"):
        t"""{"type": "integer", "format": "int64", "maximum": 9223372036854775807}""".as[Json].as[JsonSchema]
      . assert(_ == JsonSchema.Integer(maximum = Long.MaxValue, format = JsonSchema.Format.Int64))

      test(m"the boolean schema true admits anything"):
        t"true".as[Json].as[JsonSchema]
      . assert(_ == JsonSchema.Object(additionalProperties = true))

      test(m"allOf, anyOf, not and const are read"):
        t"""{"allOf": [{"type": "string"}], "anyOf": [{"type": "null"}], "not": {"type": "integer"}, "const": 1}"""
        . as[Json].as[JsonSchema]
      . assert:
          case schema: JsonSchema.Object =>
            schema.allOf.let(_.size) == 1 && schema.anyOf.let(_.size) == 1
            && schema.not.present && schema.const.present

          case _ =>
            false

      test(m"an encoded Object schema omits the unset keywords"):
        val schema: JsonSchema = JsonSchema.Object(properties = Map(t"a" -> JsonSchema.String()))
        schema.in[Json].show
      . assert(text => !text.contains(t"allOf") && !text.contains(t"additionalSchema"))

    suite(m"Newline-delimited JSON"):
      import lineSeparation.adaptiveLinefeedLineSeparation

      // NDJSON needs no bespoke type: split the source into lines and read each
      // as `Json`.
      test(m"decode NDJSON text to a List of values"):
        t"1\n2\n3".source[Text].delineate.records.map(_.read[Json].as[Int]).to[List]
      . assert(_ == List(1, 2, 3))

      test(m"NDJSON lines may hold heterogeneous values"):
        t"\"hi\"\n42\ntrue".source[Text].delineate.records.map(_.read[Json]).size
      . assert(_ == 3)

    suite(m"j\"\" interpolator"):
      test(m"Construct a number"):
        j"42"
      . assert(_ == t"42".read[Json])

      test(m"Construct an empty object"):
        j"{}"
      . assert(_ == t"{}".read[Json])

      test(m"Construct an empty array"):
        j"[]"
      . assert(_ == t"[]".read[Json])

      test(m"Object with literal value"):
        j"""{"a": 1}"""
      . assert(_ == t"""{"a": 1}""".read[Json])

      test(m"Array with literals"):
        j"""[1, 2, 3]"""
      . assert(_ == t"""[1, 2, 3]""".read[Json])

      test(m"Object with single value-position hole"):
        val x = 42
        j"""{"a": $x}"""
      . assert(_ == t"""{"a": 42}""".read[Json])

      test(m"Array with single value-position hole"):
        val x = 42
        j"""[1, $x, 3]"""
      . assert(_ == t"""[1, 42, 3]""".read[Json])

      test(m"Top-level value hole"):
        val x: Json = t"""{"y": true}""".read[Json]
        j"$x"
      . assert(_ == t"""{"y": true}""".read[Json])

      test(m"String literal"):
        j""""hello""""
      . assert(_ == t""""hello"""".read[Json])

      test(m"String with interior hole"):
        val name = t"world"
        j""""hello, $name!""""
      . assert(_ == t""""hello, world!"""".read[Json])

      test(m"Array tail spread"):
        val xs: List[Int] = List(2, 3, 4)
        j"""[1, $xs*]"""
      . assert(_ == t"""[1, 2, 3, 4]""".read[Json])

      test(m"Object rest splice"):
        val rest: Map[Text, Json] = Map(
          t"b" -> t"2".read[Json],
          t"c" -> t"3".read[Json])

        j"""{"a": 1, $rest}"""
      . assert(_ == t"""{"a": 1, "b": 2, "c": 3}""".read[Json])

    suite(m"j\"\" extractor"):
      test(m"Extract single value"):
        val scrutinee: Json = t"""{"a": 42}""".read[Json]
        scrutinee match
          case j"""{"a": $a}""" => a.as[Int]
          case _                => -1
      . assert(_ == 42)

      test(m"Extract the rest of an object's members"):
        val scrutinee: Json = t"""{"a": 1, "b": 2, "c": 3}""".read[Json]
        scrutinee match
          case j"""{"a": 1, $rest}""" => rest.as[Map[Text, Int]]
          case _                      => Map[Text, Int]()
      . assert(_ == Map(t"b" -> 2, t"c" -> 3))

      test(m"Match exact array"):
        val scrutinee: Json = t"""[1, 2, 3]""".read[Json]
        scrutinee match
          case j"""[$a, $b, $c]""" => (a.as[Int], b.as[Int], c.as[Int])
          case _                   => (0, 0, 0)
      . assert(_ == (1, 2, 3))

      test(m"Mismatched array length is rejected"):
        val scrutinee: Json = t"""[1, 2]""".read[Json]
        scrutinee match
          case j"""[$a, $b, $c]""" => true
          case _                   => false
      . assert(!_)

      test(m"Head/tail destructure"):
        val scrutinee: Json = t"""[1, 2, 3, 4]""".read[Json]
        scrutinee match
          case j"""[$head, $tail*]""" => (head.as[Int], tail.as[List[Int]])
          case _                      => (0, Nil)
      . assert(_ == (1, List(2, 3, 4)))

      test(m"Capture top-level Json"):
        val scrutinee: Json = t"""{"k": 1}""".read[Json]

        (scrutinee: @unchecked) match
          case j"$x" => x
      . assert(_ == t"""{"k": 1}""".read[Json])

      test(m"Match number literal"):
        val scrutinee: Json = t"""{"a": 42}""".read[Json]
        scrutinee match
          case j"""{"a": 42}""" => true
          case _                => false
      . assert(identity)

    suite(m"Literals constructed directly"):
      test(m"an object literal has its members in order"):
        j"""{"juliet": 13, "romeo": 16, "paris": 25}""".show
      . assert(_ == t"""{"juliet":13,"romeo":16,"paris":25}""")

      test(m"an object literal with substitutions has its members in order"):
        val age = 13
        val name = t"Juliet"
        j"""{"name": $name, "age": $age, "house": "Capulet"}""".show
      . assert(_ == t"""{"name":"Juliet","age":13,"house":"Capulet"}""")

      test(m"the literal for null is null"):
        j"null".show
      . assert(_ == t"null")

      test(m"a null within a literal is null"):
        j"""{"heir": null, "houses": [null, "Capulet"]}""".show
      . assert(_ == t"""{"heir":null,"houses":[null,"Capulet"]}""")

      test(m"a pattern of null matches null"):
        j"null" match
          case j"null" => true
          case _       => false
      . assert(identity)

      test(m"an array literal of mixed values has its elements in order"):
        val name = t"Juliet"
        j"""[1, $name, true, {"house": "Capulet"}]""".show
      . assert(_ == t"""[1,"Juliet",true,{"house":"Capulet"}]""")

    suite(m"Compile-time hole-position errors"):
      test(m"non-Iterable spread is highlighted at the splice"):
        val bad: Int = 42
        demilitarize:
          j"""[$bad*]"""
        . map(_.focus)
      . assert(_ == List("bad"))

      test(m"parse error focus is inside the literal, not the whole thing"):
        val errors = demilitarize:
          j""" {"a": 1, } """
        // The literal is 19 chars; a precise focus on the trailing `,` is shorter.
        errors.map(_.focus.length < 19)
      . assert(_ == List(true))

      test(m"a parse error is drawn where the parser stopped"):
        demilitarize:
          j"[1, 2,, 3]"
        . map(_.focus)
      . assert(_ == List(","))

      test(m"a parse error in a triple-quoted literal is drawn where it is"):
        demilitarize:
          j"""{"a": 1, }"""
        . map(_.focus)
      . assert(_ == List("}"))

      test(m"non-Iterable spread honours the `*` source skip"):
        // The spread literal has a `*` prefix in the second part that the
        // parser doesn't see. The error should still focus on `bad`, not
        // the splice plus the `*`.
        val bad: Int = 42
        demilitarize:
          j"""[$bad*]"""
        . map(_.focus)
      . assert(_ == List("bad"))

    suite(m"JSON pointer interpolator"):
      test(m"a same-document pointer parses"):
        jp"#/verona/capulet".encode
      . assert(_ == t"#/verona/capulet")

      test(m"the whole-document pointer parses"):
        jp"#".encode
      . assert(_ == t"#")

      test(m"a pointer not beginning with '#' is rejected at the first character"):
        demilitarize:
          jp"/verona/capulet"
        . map(_.focus)
      . assert(_ == List("/"))

      test(m"a fragment not beginning with '/' is rejected after the '#'"):
        demilitarize:
          jp"#verona"
        . map(_.focus)
      . assert(_ == List("v"))

      test(m"a malformed '~' escape is rejected at the '~'"):
        demilitarize:
          jp"#/verona~2capulet"
        . map(_.focus)
      . assert(_ == List("~"))

    suite(m"Specific per-path overrides"):
      val duel = Duel(Noble(t"Hal", 16), Noble(t"Percy", 40))
      val shout: Text is Json.Encodable = Json.Encodable(() => Morphology.Str): text => Json(text.upper)

      test(m"Without a Specific, all fields use default encoders"):
        duel.in[Json].show
      . assert(_ == t"""{"hero":{"name":"Hal","age":16},"rival":{"name":"Percy","age":40}}""")

      test(m"A Specific overrides one field path along its spine only"):
        given (Duel is Specific over Json.Encodable) =
          specifically:
            case root.rival.name() => shout

        duel.in[Json].show
      . assert(_ == t"""{"hero":{"name":"Hal","age":16},"rival":{"name":"PERCY","age":40}}""")

      test(m"a collection element is overridden via a local given + re-derive"):
        val nameOnly: Noble is Json.Encodable = Json.Encodable(() => Morphology.Str): w => Json(w.name)

        given (Cabal is Specific over Json.Encodable) =
          specifically:
            case root.members() =>
              given Noble is Json.Encodable = nameOnly
              summon[List[Noble] is Json.Encodable]

        Cabal(Noble(t"Brutus", 30), List(Noble(t"Cassius", 40), Noble(t"Casca", 50))).in[Json].show
      . assert(_ == t"""{"head":{"name":"Brutus","age":30},"members":["Cassius","Casca"]}""")

