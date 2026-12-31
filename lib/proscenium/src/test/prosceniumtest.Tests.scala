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

// Proscenium's collections are opaque types, and an opaque type stays transparent throughout the
// scope that defines it — including nested packages. A suite in `package proscenium` (or in a
// `proscenium.*` subpackage) therefore sees `List[Int]` as `scala.collection.immutable.List[Int]`
// and tests the stdlib rather than Proscenium. This suite lives outside that scope entirely, so
// the abstraction holds and it sees what users see: the `stdlib` bridge, `.to(…)` construction,
// the `Populated` gating, and the absence of any implicit conversion to a stdlib type.
package prosceniumtest

import soundness.*

// By name, not through `soundness.*`: the umbrella's export forwarders do not carry the opaque
// types' companions into implicit scope, so `.stdlib` and the other companion extensions do not
// resolve through them. Every library in the repo reaches these types through
// `-Yimports:…,proscenium` instead and so never meets this; a downstream user importing only
// `soundness.*` would.
import proscenium.{List, Set, Map, Sequence, Buffer, Ledger, Array}
import rudiments.occupied

// Subjects for `Discernible`: declared at the top level, since an instance is derived where its
// type is.
case class Role(name: String, act: Int) derives Discernible
case class Scene(act: Int, number: Int, lines: Long) derives Discernible
case class Act(number: Int) derives Discernible
case class Entrance(act: Int, scene: Short, aside: Boolean) derives Discernible
case class Measure(feet: Int, stress: Float) derives Discernible
case class Weight(pounds: Double) derives Discernible
case class Casting(role: Role, player: String) derives Discernible

enum Humour derives Discernible:
  case Sanguine, Choleric, Melancholic, Phlegmatic

enum Exit derives Discernible:
  case Alone
  case Pursued(by: String)
  case Carried(bearers: Int)

sealed trait Lineage derives Discernible
case object Founder extends Lineage
case class Heir(name: String, parent: Lineage) extends Lineage

// Two records which each hold the other: neither instance can be built by building the other.
case class Montague(name: String, foes: List[Capulet]) derives Discernible
case class Capulet(name: String, foes: List[Montague]) derives Discernible

// A sum whose variant has no instance of its own, and a field which `==` and the bits of it
// tell apart differently.
enum Omen derives Discernible:
  case Unread
  case Read(weight: Double)

// One with no instance of its own, and so with no equality.
case class Prop(name: String)

// One with an equality of its own which is no `Discernible`, given in its companion.
case class Cue(line: String)

object Cue:
  given equatable: (Cue is Equatable) = Equatable(_.line.length == _.line.length)

// The table behind a map, a set or a ledger, which `stdlib` wraps in a view, and its class.
def tableOf(collection: Any): AnyRef = scala.Universal.cast[Matchable](collection) match
  case view: proscenium.MapView[?, ?]    => view.table
  case view: proscenium.LedgerView[?, ?] => view.table
  case view: proscenium.SetView[?]       => view.table
  case other                             => scala.Universal.cast[AnyRef](other)

def layout(collection: Any): Text = runtimeClass(tableOf(collection)).getSimpleName.nn.tt

// A perfect map whose hash is interpreted rather than generated, which is enough to test how it
// is read: the hash was found over the digests of its keys, and is run over one word at a time.
final class Interpreted[key, +value]
  ( layout: proscenium.PerfectMap.Layout, hash: PerfectHash, discernible: key is Discernible )
extends proscenium.PerfectMap.Digested[key, value](layout, discernible, 0L):
  def locate(word: Long, table: scala.Array[Int]): Int = hash.slot(scala.Array(word), 0)

object Tests extends Suite("prelude-consumer", m"Proscenium consumer-view tests"):
  def run(): Unit =
    suite(m"The stdlib bridge"):
      test(m"a list crosses to the stdlib"):
        List(1, 2, 3).stdlib
      . assert(_ == scala.collection.immutable.List(1, 2, 3))

      test(m"a set crosses to the stdlib"):
        Set(1, 2, 2).stdlib
      . assert(_ == scala.collection.immutable.Set(1, 2))

      test(m"a map crosses to the stdlib"):
        Map(t"a" -> 1).stdlib
      . assert(_ == scala.collection.immutable.Map(t"a" -> 1))

      test(m"a sequence crosses to the stdlib"):
        Sequence(1, 2, 3).stdlib
      . assert(_ == scala.collection.immutable.Vector(1, 2, 3))

      test(m"a ledger crosses to the stdlib keeping its order"):
        Ledger(t"b" -> 2, t"a" -> 1).keys.to[List]
      . assert(_ == List(t"b", t"a"))

      test(m"a frozen array crosses to the stdlib as an ArraySeq"):
        Array(1, 2, 3).to[List]
      . assert(_ == List(1, 2, 3))

    // The compiler would otherwise write a lookup of the tag wherever one is wanted (#2919)
    suite(m"The tags the prelude holds"):
      test(m"the tag of a byte is the standard library's"):
        proscenium.byteClassTag.runtimeClass
      . assert(_ == java.lang.Byte.TYPE)

      test(m"the tag of a string makes an array of strings"):
        runtimeClass(proscenium.stringClassTag.newArray(1))
      . assert(_ == scala.Predef.classOf[scala.Array[String]])

      test(m"an array of longs is made with the tag the prelude holds"):
        Array.allocate[Long](2).length
      . assert(_ == 2)

    suite(m"Building the opaque types from stdlib collections"):
      test(m"a stdlib collection builds a list"):
        val list: List[Int] = List.from(scala.collection.immutable.List(1, 2))
        list.stdlib
      . assert(_ == scala.collection.immutable.List(1, 2))

      test(m"a stdlib collection builds a set"):
        val set: Set[Int] = Set.from(scala.collection.immutable.List(1, 1, 2))
        set.stdlib
      . assert(_ == scala.collection.immutable.Set(1, 2))

      test(m"a stdlib collection builds a ledger in insertion order"):
        val ledger: Ledger[Int, Text] =
          scala.collection.immutable.List((2, t"b"), (1, t"a")).to(Ledger)

        ledger.keys.to[List]
      . assert(_ == List(2, 1))

      // Aspirational: `List`, `Set`, `Map` and `Ledger` each provide a `factory` conversion so
      // that `.to(…)` builds them, but `Sequence` does not, so it is the one opaque collection
      // that cannot be built this way. The omission looks accidental rather than intended —
      // `Sequence`'s only deliberate omission is documented as the conversion in the *other*
      // direction.
      aspirationally:
        test(m"a stdlib collection builds a sequence"):
          demilitarize:
            val sequence: Sequence[Int] = scala.collection.immutable.List(1, 2).to[Sequence]
          . map(_.message)
        . assert(_.nil)

    suite(m"Cases which cannot be switched"):
      test(m"a switch of constants is accepted"):
        demilitarize:
          def act(name: String): Int = name.switch:
            case "Hamlet"  => 5
            case "Macbeth" => 5
            case _         => 0
      . assert(_ == Nil)

      test(m"a case matching everything must be the last"):
        demilitarize:
          def act(name: String): Int = name.switch:
            case "Hamlet" => 5
            case other    => 0
            case "Lear"   => 5
        . map(_.message).exists(_.contains("cannot be switched"))
      . assert(_ == true)

      test(m"some position must be a constant in every case"):
        demilitarize:
          def scene(pair: (String, Int)): Int = pair.switch:
            case ("Hamlet", _) => 1
            case (_, 3)        => 2
        . map(_.message).exists(_.contains("cannot be switched"))
      . assert(_ == true)

      test(m"a floating-point constant is not switched"):
        demilitarize:
          def sign(value: Double): Int = value.switch:
            case 0.0 => 0
            case 1.0 => 1
        . map(_.message).exists(_.contains("cannot be switched"))
      . assert(_ == true)

      test(m"a test of a value's type is not switched"):
        demilitarize:
          def size(value: Any): Int = value.switch:
            case text: String => 1
            case 1            => 2
        . map(_.message).exists(_.contains("cannot be switched"))
      . assert(_ == true)

    suite(m"Non-emptiness proofs"):
      // From outside the package these are the operations that matter: `head` is total only on
      // a `Populated` receiver, and the proof comes either from a literal constructor's arity
      // or from `occupied`'s single check.
      test(m"a literal list is branded as populated"):
        demilitarize:
          val list: List[Int] & Populated = List(1, 2, 3)
      . assert(_ == Nil)

      test(m"a varargs list is not branded, since its arity is not statically known"):
        demilitarize:
          val elements = scala.Seq(1, 2, 3)
          val list: List[Int] & Populated = List(elements*)
      . assert(!_.nil)

      test(m"a literal sequence is branded as populated"):
        demilitarize:
          val sequence: Sequence[Int] & Populated = Sequence(1, 2, 3)
      . assert(_ == Nil)

      test(m"head reads the first element of a branded list"):
        List(4, 5, 6).head
      . assert(_ == 4)

      test(m"occupied mints a proof for a non-empty list"):
        List(7, 8).occupied.let(_.head)
      . assert(_ == 7)

      test(m"occupied yields Unset for an empty list"):
        List.empty[Int].occupied
      . assert(_ == Unset)

      test(m"head without a proof is Optional"):
        val elements = scala.Seq(1, 2, 3)
        List(elements*).head
      . assert(_ == 1)

      test(m"head is available once occupied has proven non-emptiness"):
        demilitarize:
          val elements = scala.Seq(1, 2, 3)
          List(elements*).occupied.let(_.head)
      . assert(_ == Nil)

    suite(m"Opacity"):
      // The point of the opaque alias: a Proscenium collection is not a stdlib one, and there is
      // deliberately no implicit conversion either way.
      test(m"a list is not a stdlib list"):
        demilitarize:
          val list: scala.collection.immutable.List[Int] = List(1, 2, 3)
      . assert(!_.nil)

      test(m"a stdlib list is not a list"):
        demilitarize:
          val list: List[Int] = scala.collection.immutable.List(1, 2, 3)
      . assert(!_.nil)

      test(m"a ledger is not a map"):
        demilitarize:
          val map: Map[Int, Int] = Ledger(1 -> 1)
      . assert(!_.nil)

    // `Map.build` lends a mutable builder to a block and hands back an ordinary `Map`. Six
    // entries or so matter here: a build of five or more is a flat hash table, and four or
    // fewer the standard library's small maps, and the two must be indistinguishable.
    suite(m"Building a map in place"):
      def cast: Map[Text, Int] = Map.build[Text, Int]: map =>
        map(t"Hamlet") = 30
        map(t"Ophelia") = 18
        map(t"Laertes") = 25
        map(t"Gertrude") = 50
        map(t"Claudius") = 55
        map(t"Horatio") = 30

      val literal: Map[Text, Int] =
        Map
          ( t"Hamlet" -> 30, t"Ophelia" -> 18, t"Laertes" -> 25, t"Gertrude" -> 50,
            t"Claudius" -> 55, t"Horatio" -> 30 )

      test(m"a built map equals the literal with the same entries"):
        cast == literal
      . assert(_ == true)

      test(m"the literal equals the built map too"):
        literal == cast
      . assert(_ == true)

      test(m"a built map hashes as the literal does"):
        Universal.hashCode(cast)
      . assert(_ == Universal.hashCode(literal))

      test(m"a built map reads a key that was written"):
        cast.at(t"Laertes")
      . assert(_ == 25)

      test(m"a built map has no value for a key that was not written"):
        cast.at(t"Yorick")
      . assert(_ == Unset)

      test(m"a built map counts its entries"):
        cast.size
      . assert(_ == 6)

      test(m"a built map yields every key"):
        cast.keys
      . assert(_ == literal.keys)

      test(m"a later write to the same key replaces the earlier one"):
        Map.build[Text, Int]: map =>
          map(t"Hamlet") = 29
          map(t"Ophelia") = 18
          map(t"Laertes") = 25
          map(t"Gertrude") = 50
          map(t"Claudius") = 55
          map(t"Hamlet") = 30
      . assert(_ == Map(t"Hamlet" -> 30, t"Ophelia" -> 18, t"Laertes" -> 25, t"Gertrude" -> 50,
          t"Claudius" -> 55))

      test(m"the builder answers what it holds while it is being filled"):
        var seen: (Boolean, Boolean, Int) = (false, false, 0)

        Map.build[Text, Int]: map =>
          map(t"Hamlet") = 30
          seen = (map.defines(t"Hamlet"), map.defines(t"Ophelia"), map.size)

        seen
      . assert(_ == (true, false, 1))

      test(m"an empty build is the empty map"):
        Map.build[Text, Int] { map => () }
      . assert(_ == Map.empty[Text, Int])

      test(m"a build of one entry equals the literal"):
        Map.build[Text, Int] { map => map(t"Hamlet") = 30 }
      . assert(_ == Map(t"Hamlet" -> 30))

      test(m"a build of four entries equals the literal"):
        Map.build[Int, Int] { map => List(1, 2, 3, 4).each { index => map(index) = index*index } }
      . assert(_ == Map(1 -> 1, 2 -> 4, 3 -> 9, 4 -> 16))

      test(m"a build of five entries equals the literal"):
        Map.build[Int, Int]: map =>
          List(1, 2, 3, 4, 5).each { index => map(index) = index*index }
      . assert(_ == Map(1 -> 1, 2 -> 4, 3 -> 9, 4 -> 16, 5 -> 25))

      test(m"a large build keeps every entry through its growth"):
        val squares = Map.build[Int, Int]: map =>
          var index = 0

          while index < 10000 do
            map(index) = index*index
            index += 1

        var found = 0
        var index = 0

        while index < 10000 do
          if squares.at(index) == index*index then found += 1
          index += 1

        (squares.size, found, squares.at(10000))
      . assert(_ == (10000, 10000, Unset))

      test(m"defining a key on a built map leaves the original as it was"):
        val original = cast
        import dysasymptotics.linearEdit
        val extended = original.define(t"Yorick", 7)
        (original.size, original.at(t"Yorick"), extended.size, extended.at(t"Yorick"))
      . assert(_ == (6, Unset, 7, 7))

      test(m"a built map that has been defined on still equals the literal"):
        val original = cast
        import dysasymptotics.linearEdit
        original.define(t"Yorick", 7)
        original == literal
      . assert(_ == true)

      test(m"omitting a key from a built map removes only that key"):
        import dysasymptotics.linearEdit
        cast.omit(t"Claudius")
      . assert(_ == Map(t"Hamlet" -> 30, t"Ophelia" -> 18, t"Laertes" -> 25, t"Gertrude" -> 50,
          t"Horatio" -> 30))

      test(m"omitting a key that is not there gives an equal map"):
        import dysasymptotics.linearEdit
        cast.omit(t"Yorick")
      . assert(_ == literal)

      // A test of the primitive beneath `.to(Map)` and the companion's `Factory`, not a way to
      // convert: the standard library's own `from` would copy a built map into a tree.
      test(m"the from primitive hands a built map back uncopied"):
        val raw = cast.stdlib
        scala.Universal.eq(tableOf(Map.from(raw).stdlib), tableOf(raw))
      . assert(_ == true)

      // Keys are compared as the standard library compares them, so that a map answers the
      // same before and after it has grown its persistent tree: a `Long` one is an `Int` one.
      test(m"numeric keys of different types are the same key"):
        // Keys of `Any` have only the universal instance, named here as it must be.
        given keys: (Any is Discernible) = Universal.cast[Any is Discernible](Equatable.Universal)

        val numbers = Map.build[Any, Text]: map =>
          map(1) = t"one"
          map(2) = t"two"
          map(3) = t"three"
          map(4) = t"four"
          map(5) = t"five"
          map(1L) = t"uno"

        import dysasymptotics.linearEdit
        (numbers.size, numbers.at(1), numbers.at(2.0), numbers.define(6, t"six").at(1L))
      . assert(_ == (5, t"uno", t"two", t"uno"))

      test(m"a map may be keyed by null"):
        val keyed = Map.build[Text | Null, Int]: map =>
          map(null) = 0
          map(t"Hamlet") = 30
          map(t"Ophelia") = 18
          map(t"Laertes") = 25
          map(t"Gertrude") = 50

        import dysasymptotics.linearEdit
        (keyed.size, keyed.at(null), keyed.defines(null), keyed.define(t"Horatio", 30).at(null))
      . assert(_ == (5, 0, true, 0))

      test(m"a block that only writes to its builder compiles"):
        demilitarize:
          Map.build[Int, Int] { map => map(1) = 2 }
      . assert(_ == Nil)

      test(m"the builder cannot outlive its block"):
        demilitarize:
          var later: () => Unit = () => ()
          Map.build[Int, Int] { map => later = () => map(1) = 2 }
          later()
      . assert(!_.nil)

    suite(m"Discernible"):
      def lawful[value](left: value, right: value)(using discernible: value is Discernible)
      :   Boolean =

        val equal = discernible.equal(left, right)
        val hashed = discernible.hash(left) == discernible.hash(right)
        val digested = discernible.digest(left) == discernible.digest(right)
        val seeded = discernible.hash(left, 7L) == discernible.hash(right, 7L)

        (!equal || (hashed && seeded)) && (!hashed || discernible.residual(left, right) == equal) &&
          hashed == digested && discernible.hash(left) == Discernible.finish(discernible.digest(left))

      test(m"equal products are equal and hash alike"):
        val discernible = summon[Role is Discernible]
        val first = Role("Viola", 1)
        val second = Role("Viola", 1)
        (discernible.equal(first, second), discernible.hash(first) == discernible.hash(second))
      . assert(_ == (true, true))

      test(m"products which differ in one field are not equal"):
        val discernible = summon[Role is Discernible]

        ( discernible.equal(Role("Viola", 1), Role("Viola", 2)),
          discernible.equal(Role("Viola", 1), Role("Feste", 1)) )
      . assert(_ == (false, false))

      test(m"the law holds across a grid of products"):
        val scenes =
          for act <- 0 to 4; number <- 0 to 4; lines <- scala.List(0L, 1L, -1L, 1L << 40)
          yield Scene(act, number, lines)

        scenes.forall { left => scenes.forall(lawful(left, _)) }
      . assert(_ == true)

      test(m"the law holds for nested products and sums"):
        val castings =
          for name <- scala.List("Viola", "Feste", "Maria"); act <- 0 to 2
              player <- scala.List("Kempe", "Burbage")
          yield Casting(Role(name, act), player)

        val exits = scala.List(Exit.Alone, Exit.Pursued("a bear"), Exit.Pursued("Fortune"),
            Exit.Carried(2), Exit.Carried(4))

        castings.forall { left => castings.forall(lawful(left, _)) }
        && exits.forall { left => exits.forall(lawful(left, _)) }
      . assert(_ == true)

      test(m"lists are the same element by element, in order"):
        val discernible = summon[List[Role] is Discernible]
        val cast: List[Role] = List(Role("Viola", 1), Role("Feste", 2))

        ( discernible.equal(cast, List(Role("Viola", 1), Role("Feste", 2))),
          discernible.equal(cast, List(Role("Feste", 2), Role("Viola", 1))),
          discernible.equal(cast, List(Role("Viola", 1))),
          lawful(cast, List(Role("Viola", 1), Role("Feste", 2))), lawful(cast, List(Role("Viola", 1))) )
      . assert(_ == (true, false, false, true, true))

      test(m"a list of lists differs from the list of their elements"):
        val discernible = summon[List[List[Int]] is Discernible]
        val nested = List(List(1), List(2, 3))
        val shifted = List(List(1, 2), List(3))
        (discernible.equal(nested, shifted), discernible.hash(nested) == discernible.hash(shifted))
      . assert(_ == (false, false))

      test(m"a list of a sum's variant is compared by the sum's instance"):
        def same[value](left: value, right: value)(using discernible: Discernible { type Self >: value })
        :   Boolean =

          discernible.equal(left, right)

        val heirs: List[Heir] = List(Heir("Hal", Founder))
        (same(heirs, List(Heir("Hal", Founder))), same(heirs, List(Heir("Hotspur", Founder))))
      . assert(_ == (true, false))

      test(m"sequences are the same element by element"):
        val discernible = summon[Sequence[Weight] is Discernible]

        ( discernible.equal(Sequence(Weight(Double.NaN)), Sequence(Weight(Double.NaN))),
          discernible.equal(Sequence(Weight(0.0)), Sequence(Weight(-0.0))) )
      . assert(_ == (true, false))

      test(m"sets are the same whatever order they were made in"):
        val discernible = summon[Set[Int] is Discernible]
        val first = Set(1, 2, 3, 4, 5, 6)
        val second = Set(6, 5, 4, 3, 2, 1)

        ( discernible.equal(first, second), discernible.hash(first) == discernible.hash(second),
          discernible.hash(first, 7L) == discernible.hash(second, 7L),
          discernible.equal(first, Set(1, 2, 3)) )
      . assert(_ == (true, true, true, false))

      test(m"ledgers are the same only if their entries are in the same order"):
        val first = Ledger(1 -> t"one", 2 -> t"two")
        val second = Ledger(2 -> t"two", 1 -> t"one")
        val discernible = summon[Ledger[Int, Text] is Discernible]

        ( first == Ledger(1 -> t"one", 2 -> t"two"), first == second,
          discernible.hash(first) == discernible.hash(Ledger(1 -> t"one", 2 -> t"two")),
          first == Ledger(1 -> t"one") )
      . assert(_ == (true, false, true, false))

      test(m"maps are the same if each key has the same value"):
        val discernible = summon[Map[Int, Weight] is Discernible]
        val first = Map(1 -> Weight(1.0), 2 -> Weight(Double.NaN))
        val second = Map(2 -> Weight(Double.NaN), 1 -> Weight(1.0))

        ( discernible.equal(first, second), discernible.hash(first) == discernible.hash(second),
          discernible.equal(first, Map(1 -> Weight(1.0), 2 -> Weight(2.0))),
          discernible.equal(first, Map(1 -> Weight(1.0))) )
      . assert(_ == (true, true, false, false))

      test(m"tuples are the same field by field"):
        val discernible = summon[(Int, Role, Weight) is Discernible]
        val first = (1, Role("Viola", 1), Weight(Double.NaN))

        ( discernible.equal(first, (1, Role("Viola", 1), Weight(Double.NaN))),
          discernible.equal(first, (2, Role("Viola", 1), Weight(Double.NaN))),
          lawful(first, (1, Role("Viola", 1), Weight(Double.NaN))),
          summon[(Int, Int) is Discernible].equal((1, 2), (1, 2)),
          summon[(Int, Int, Int, Int, Int, Int) is Discernible].equal((1, 2, 3, 4, 5, 6), (1, 2, 3, 4, 5, 7)) )
      . assert(_ == (true, false, true, true, false))

      test(m"an optional value is compared by its type's instance, and Unset is itself"):
        val discernible = summon[Optional[Weight] is Discernible]
        val absent: Optional[Weight] = Unset

        ( discernible.equal(Weight(Double.NaN), Weight(Double.NaN)), discernible.equal(absent, Unset),
          discernible.equal(absent, Weight(0.0)), discernible.equal(Weight(0.0), absent),
          discernible.hash(absent) == discernible.hash(Unset), lawful(absent, Weight(1.0)) )
      . assert(_ == (true, true, false, false, true, true))

      test(m"a nullable value is compared by its type's instance, and null is itself"):
        val discernible = summon[(Weight | Null) is Discernible]

        ( discernible.equal(Weight(Double.NaN), Weight(Double.NaN)), discernible.equal(null, null),
          discernible.equal(null, Weight(0.0)), discernible.equal(Weight(0.0), null) )
      . assert(_ == (true, true, false, false))

      test(m"an object in a union is itself and nothing else"):
        val discernible = summon[(Weight | Founder.type) is Discernible]

        ( discernible.equal(Founder, Founder), discernible.equal(Founder, Weight(0.0)),
          discernible.equal(Weight(Double.NaN), Weight(Double.NaN)) )
      . assert(_ == (true, false, true))

      test(m"structures of keys which agree with `==` keep the table for `==`"):
        val pairs = Map.build[(Int, String), Int]: map =>
          for index <- 1 to 9 do map((index, "a")) = index

        val lists = Map.build[List[Optional[Int]], Int]: map =>
          for index <- 1 to 9 do map(List(index, Unset)) = index

        ( pairs.at((3, "a")), lists.at(List(4, Unset)),
          layout(pairs), layout(lists) )
      . assert(_ == (3, 4, t"FlatMap", t"FlatMap"))

      test(m"a structure of keys with an instance of their own is kept by it"):
        val weights = Map.build[List[Weight], Int]: map =>
          for index <- 1 to 9 do map(List(Weight(index.toDouble), Weight(Double.NaN))) = index

        ( weights.at(List(Weight(3.0), Weight(Double.NaN))),
          layout(weights) )
      . assert(_ == (3, t"DiscernedMap"))

      test(m"a product of one exact field is exact"):
        summon[Act is Discernible].isInstanceOf[Discernible.Exact[?]]
      . assert(_ == true)

      test(m"an enum of singletons is exact, and each case its own"):
        val discernible = summon[Humour is Discernible]

        ( discernible.isInstanceOf[Discernible.Exact[?]],
          Humour.values.map(discernible.hash(_)).distinct.length,
          discernible.equal(Humour.Choleric, Humour.Choleric),
          discernible.equal(Humour.Choleric, Humour.Sanguine) )
      . assert(_ == (true, 4, true, false))

      test(m"a sum tells its variants and their contents apart"):
        val discernible = summon[Exit is Discernible]

        ( discernible.equal(Exit.Pursued("a bear"), Exit.Pursued("a bear")),
          discernible.equal(Exit.Pursued("a bear"), Exit.Pursued("Fortune")),
          discernible.equal(Exit.Alone, Exit.Carried(0)),
          discernible.equal(Exit.Alone, Exit.Alone) )
      . assert(_ == (true, false, false, true))

      test(m"a recursive sum is compared to its full depth"):
        val discernible = summon[Lineage is Discernible]
        val first: Lineage = Heir("Hal", Heir("Bolingbroke", Founder))
        val second: Lineage = Heir("Hal", Heir("Bolingbroke", Founder))
        val third: Lineage = Heir("Hal", Heir("Gaunt", Founder))

        ( discernible.equal(first, second), discernible.hash(first) == discernible.hash(second),
          discernible.equal(first, third), lawful(first, third) )
      . assert(_ == (true, true, false, true))

      test(m"frozen arrays of bytes are the same when their bytes are"):
        val first: Array[Byte]^{} = Array[Byte](1, 2, 3, 4, 5, 6, 7, 8, 9, 10)
        val second: Array[Byte]^{} = Array[Byte](1, 2, 3, 4, 5, 6, 7, 8, 9, 10)
        val third: Array[Byte]^{} = Array[Byte](1, 2, 3, 4, 5, 6, 7, 8, 9, 11)
        val prefix: Array[Byte]^{} = Array[Byte](1, 2, 3, 4, 5, 6, 7, 8, 9)
        val discernible = summon[(Array[Byte]^{}) is Discernible]

        ( first == second, discernible.hash(first) == discernible.hash(second), first == third,
          first == prefix, lawful(first, third), lawful(first, prefix) )
      . assert(_ == (true, true, false, false, true, true))

      test(m"frozen arrays of records are compared by the records' instance"):
        val first: Array[Heir]^{} = Array(Heir("Hal", Founder), Heir("Poins", Founder))
        val second: Array[Heir]^{} = Array(Heir("Hal", Founder), Heir("Poins", Founder))
        val third: Array[Heir]^{} = Array(Heir("Hal", Founder), Heir("Humphrey", Founder))
        val empty: Array[Heir]^{} = Array[Heir]()

        (first == second, first == third, first == empty, empty == Array[Heir](), lawful(first, third))
      . assert(_ == (true, false, false, true, true))

      test(m"two records which hold each other are each compared"):
        val discernible = summon[Montague is Discernible]
        val first = Montague("Romeo", List(Capulet("Tybalt", List(Montague("Mercutio", List())))))
        val second = Montague("Romeo", List(Capulet("Tybalt", List(Montague("Mercutio", List())))))
        val third = Montague("Romeo", List(Capulet("Tybalt", List(Montague("Benvolio", List())))))

        ( discernible.equal(first, second), discernible.hash(first) == discernible.hash(second),
          discernible.equal(first, third),
          summon[Capulet is Discernible].equal(Capulet("Tybalt", List(first)), Capulet("Tybalt",
          List(third))) )
      . assert(_ == (true, true, false, false))

      test(m"a variant with no instance of its own is derived, not compared by `==`"):
        val discernible = summon[Omen is Discernible]

        ( discernible.equal(Omen.Read(Double.NaN), Omen.Read(Double.NaN)),
          discernible.equal(Omen.Read(0.0), Omen.Read(-0.0)),
          discernible.hash(Omen.Read(Double.NaN)) == discernible.hash(Omen.Read(Double.NaN)),
          discernible.equal(Omen.Unread, Omen.Read(0.0)) )
      . assert(_ == (true, false, true, false))

      test(m"a record with a `var` field cannot derive an instance"):
        demilitarize:
          // [test-harness] the capture checker would reject an untracked `var` before the derivation ran
          case class Tally(@scala.caps.unsafe.untrackedCaptures var count: Int)
          derives Discernible
        . map(_.message)
      . assert(_.exists(_.contains("is a `var`")))

      test(m"a mutable class cannot derive an instance"):
        demilitarize:
          case class Ledger(entries: Int) extends scala.caps.Mutable derives Discernible
        . map(_.message)
      . assert(_.exists(_.contains("is mutable")))

      test(m"floating-point fields are compared by their bits"):
        val discernible = summon[Weight is Discernible]

        ( discernible.equal(Weight(Double.NaN), Weight(Double.NaN)),
          discernible.equal(Weight(0.0), Weight(-0.0)) )
      . assert(_ == (true, false))

      test(m"projections choose the parts which tell values apart"):
        val discernible = Discernible.by[Role](_.name)
        val first = Role("Viola", 1)
        val second = Role("Viola", 5)

        ( discernible.equal(first, second), discernible.hash(first) == discernible.hash(second),
          discernible.equal(first, Role("Feste", 1)) )
      . assert(_ == (true, true, false))

      test(m"a projection may compute what it gives"):
        val discernible = Discernible.by[Role](_.name.toLowerCase.nn, _.act)

        ( discernible.equal(Role("Viola", 1), Role("VIOLA", 1)),
          discernible.equal(Role("Viola", 1), Role("VIOLA", 2)),
          lawful(Role("Viola", 1), Role("VIOLA", 1))(using discernible) )
      . assert(_ == (true, false, true))

      test(m"a derived instance is found whichever of the two is asked for"):
        // The same instance, by identity: instances have no equality of their own.
        Universal.eq(summon[Role is Equatable], summon[Role is Discernible])
      . assert(_ == true)

      test(m"a type with no instance has no equality"):
        demilitarize(summon[Prop is Discernible])
      . assert(!_.nil)

      test(m"a seeded hash of a string differs with its seed"):
        val discernible = summon[String is Discernible]
        discernible.hash("Illyria", 1L) == discernible.hash("Illyria", 2L)
      . assert(_ == false)

      test(m"a map keeps its keys by a derived instance"):
        val map = Map.build[Weight, Text]: map =>
          map(Weight(Double.NaN)) = t"none"
          map(Weight(0.0)) = t"nothing"
          map(Weight(-0.0)) = t"less than nothing"

        (map.size, map.at(Weight(Double.NaN)), map.at(Weight(-0.0)))
      . assert(_ == (3, t"none", t"less than nothing"))

      test(m"an instance cannot be written by hand"):
        demilitarize:
          new Discernible.Derived[Int]:
            def digest(value: Int): Long = 0L
            def hash(value: Int): Long = 0L
            def hash(value: Int, seed: Long): Long = 0L
            def equal(left: Int, right: Int): Boolean = true
            def residual(left: Int, right: Int): Boolean = false
      . assert(!_.nil)

      test(m"an equality in a companion is the one found"):
        // By identity, as above.
        Universal.eq(summon[Cue is Equatable], Cue.equatable)
      . assert(_ == true)

      test(m"a large map of derived keys finds each of them"):
        val map = Map.build[Scene, Int]: map =>
          for act <- 1 to 5; number <- 1 to 40 do map(Scene(act, number, 0L)) = act*100 + number

        ( map.size, map.at(Scene(3, 17, 0L)), map.at(Scene(5, 40, 0L)), map.defines(Scene(6, 1, 0L)),
          map.defines(Scene(3, 17, 1L)) )
      . assert(_ == (200, 317, 540, false, false))

      test(m"a key written twice to a map of derived keys is one key"):
        val map = Map.build[Role, Int]: map =>
          for count <- 1 to 3; act <- 1 to 20 do map(Role("Viola", act)) = count

        (map.size, map.at(Role("Viola", 20)))
      . assert(_ == (20, 3))

      test(m"a map of derived keys keeps its instance when it is updated"):
        val weights = Map.build[Weight, Int]: map =>
          for pounds <- 1 to 10 do map(Weight(pounds.toDouble)) = pounds

        import dysasymptotics.linearEdit
        val more = weights.define(Weight(Double.NaN), 0).define(Weight(Double.NaN), -1)
        (more.size, more.at(Weight(Double.NaN)), more.omit(Weight(Double.NaN)).size, weights.size)
      . assert(_ == (11, -1, 10, 10))

      test(m"a map of derived keys keeps its instance when its values are mapped"):
        val weights = Map.build[Weight, Int]: map =>
          map(Weight(Double.NaN)) = 1
          map(Weight(0.0)) = 2

        val doubled = Map.map(weights, (value: Int) => value*2)
        import dysasymptotics.linearEdit
        (doubled.size, doubled.at(Weight(Double.NaN)), doubled.define(Weight(Double.NaN), 0).size)
      . assert(_ == (2, 2, 2))

      test(m"a map of derived keys takes another's entries by its instance"):
        val first = Map.build[Weight, Int] { map => map(Weight(Double.NaN)) = 1 }
        val second = Map.build[Weight, Int] { map => map(Weight(Double.NaN)) = 2 }
        val joined = Map.concat(first, second)
        (joined.size, joined.at(Weight(Double.NaN)))
      . assert(_ == (1, 2))

      test(m"an empty map of derived keys keeps its instance"):
        val empty = Map.build[Weight, Int] { map => () }
        import dysasymptotics.linearEdit
        val one = empty.define(Weight(Double.NaN), 1).define(Weight(Double.NaN), 2)
        (empty.size, empty.nil, one.size)
      . assert(_ == (0, true, 1))

      test(m"a map of derived keys is traversed over every entry"):
        val map = Map.build[Act, Int] { map => for number <- 1 to 9 do map(Act(number)) = number }
        (Map.keys(map).size, List.size(Map.values(map)))
      . assert(_ == (9, 9))

      // A union of members told apart by their classes is compared member by member.
      test(m"a union's equal values of one member are equal and hash alike"):
        val discernible = summon[(Int | Text) is Discernible]
        lawful[Int | Text](Text("Viola"), Text("Viola")) && discernible.equal(3, 3)
      . assert(_ == true)

      test(m"values of different members of a union are unequal"):
        val discernible = summon[(Byte | Int) is Discernible]
        (discernible.equal(1.toByte, 1), discernible.equal(1, 1), discernible.equal(1, 2))
      . assert(_ == (false, true, false))

      test(m"a union's hash agrees with its equality"):
        lawful[Int | Text](7, 7) && lawful[Int | Text](7, Text("7"))
        && lawful[Long | Role](Role("Feste", 2), Role("Feste", 2))
      . assert(_ == true)

      test(m"an optional union compares its set values member by member"):
        val discernible = summon[Optional[Int | Text] is Discernible]

        ( discernible.equal(Unset, Unset), discernible.equal(Unset, 1), discernible.equal(1, 1),
          discernible.equal(Text("1"), 1) )
      . assert(_ == (true, false, true, false))

      test(m"a three-member union compares each member by its own instance"):
        val discernible = summon[(Int | Text | Role) is Discernible]

        ( discernible.equal(Role("Viola", 1), Role("Viola", 1)),
          discernible.equal(Role("Viola", 1), Text("Viola")),
          discernible.equal(Text("Viola"), Text("Viola")), discernible.equal(4, Role("Viola", 4)) )
      . assert(_ == (true, false, true, false))

    // `Set.build` is `Map.build` for a set. `Weight(Double.NaN)` tells the two policies apart:
    // the derived instance finds it again, and `==` never would.
    suite(m"Building a set in place"):
      val nan = Weight(Double.NaN)

      def weights(pounds: Double*): Set[Weight] = Set.build[Weight]: set =>
        pounds.foreach { pound => set.add(Weight(pound)) }

      test(m"a built set equals the literal with the same elements"):
        Set.build[Int] { set => List(1, 2, 3, 4, 5, 6).each(set.add(_)) }
      . assert(_ == Set(1, 2, 3, 4, 5, 6))

      test(m"an element added twice to a built set is one element"):
        val set = Set.build[Text]: set =>
          set.add(t"Hamlet")
          set.add(t"Ophelia")
          set.add(t"Hamlet")

        (Set.size(set), Set.has(set, t"Hamlet"), Set.has(set, t"Laertes"))
      . assert(_ == (2, true, false))

      test(m"the builder answers what it holds while it is being filled"):
        var seen: (Boolean, Boolean, Int) = (false, false, 0)

        Set.build[Text]: set =>
          set.add(t"Hamlet")
          seen = (set.has(t"Hamlet"), set.has(t"Ophelia"), set.size)

        seen
      . assert(_ == (true, false, 1))

      test(m"an empty build is the empty set"):
        Set.build[Text] { set => () }
      . assert(_ == Set.empty[Text])

      test(m"a large built set holds every element and no other"):
        val set = Set.build[Int]: set =>
          var index = 0

          while index < 10000 do
            set.add(index*3)
            index += 1

        (Set.size(set), (0 until 10000).forall { index => Set.has(set, index*3) }, Set.has(set, 1))
      . assert(_ == (10000, true, false))

      test(m"a set keeps its elements by a derived instance"):
        val set = weights(Double.NaN, 0.0, Double.NaN)
        (Set.size(set), Set.has(set, nan), Set.has(set, Weight(-0.0)))
      . assert(_ == (2, true, false))

      test(m"a set of derived elements keeps its instance when it is updated"):
        val set = Set.insert(Set.insert(weights(1.0, 2.0, 3.0, 4.0, 5.0, 6.0), nan), nan)
        (Set.size(set), Set.has(set, nan), Set.size(Set.except(set, weights(Double.NaN))))
      . assert(_ == (7, true, 6))

      test(m"an empty set of derived elements keeps its instance"):
        val set = Set.insert(Set.insert(weights(), nan), nan)
        (Set.size(set), Set.has(set, nan))
      . assert(_ == (1, true))

      test(m"a union of sets of derived elements is made by their instance"):
        val set = Set.concat(weights(Double.NaN, 1.0), weights(Double.NaN, 2.0))
        (Set.size(set), Set.has(set, nan), Set.size(Set.insert(set, nan)))
      . assert(_ == (3, true, 3))

      test(m"an intersection of sets of derived elements is made by it too"):
        val set = Set.intersect(weights(Double.NaN, 1.0, 2.0), weights(Double.NaN, 2.0, 3.0))
        (Set.size(set), Set.has(set, nan), Set.size(Set.insert(set, nan)))
      . assert(_ == (2, true, 2))

      test(m"a difference of sets of derived elements is made by it too"):
        val set = Set.except(weights(Double.NaN, 1.0, 2.0), weights(2.0, 3.0))
        (Set.size(set), Set.has(set, nan), Set.size(Set.insert(set, nan)))
      . assert(_ == (2, true, 2))

      test(m"the keys of a map of derived keys are kept by its instance"):
        val map = Map.build[Weight, Int]: map =>
          map(nan) = 1
          map(Weight(1.0)) = 2

        val keys = Map.keys(map)
        (Set.size(keys), Set.has(keys, nan), Set.size(Set.insert(keys, nan)))
      . assert(_ == (2, true, 2))

      test(m"a set of derived elements equals one of the same elements"):
        weights(1.0, 2.0, 3.0) == weights(3.0, 2.0, 1.0) && weights(1.0) != weights(2.0)
      . assert(_ == true)

    suite(m"Building the ordered shapes in place"):
      test(m"a built list holds what was added, in order"):
        List.build[Text]: list =>
          list.add(t"Hamlet")
          list.add(t"Ophelia")
          list.add(t"Hamlet")
      . assert(_ == List(t"Hamlet", t"Ophelia", t"Hamlet"))

      test(m"an empty build is the empty list"):
        List.build[Text] { list => () }
      . assert(_ == List.empty[Text])

      test(m"a built sequence holds what was added, in order"):
        var seen = 0

        val sequence = Sequence.build[Int]: buffer =>
          for number <- 1 to 100 do buffer.add(number*number)
          seen = buffer.size

        (seen, sequence == Sequence.from((1 to 100).map { number => number*number }))
      . assert(_ == (100, true))

      test(m"a built ledger keeps its keys in the order they were written"):
        Ledger.build[Text, Int]: ledger =>
          ledger(t"Lear") = 80
          ledger(t"Kent") = 48
          ledger(t"Lear") = 81
      . assert(_ == Ledger(t"Lear" -> 81, t"Kent" -> 48))

      test(m"a gathered array is exactly as long as what was added"):
        val array = Array.gather[Int]: array =>
          for number <- 1 to 40 do array.add(number)

        (array.length, array.to[List])
      . assert(_ == (40, List.range(1, 41)))

      test(m"an empty gathering is the empty array"):
        Array.gather[Int] { array => () }.length
      . assert(_ == 0)

    suite(m"Products packed into one word"):
      val entrance = summon[Entrance is Discernible]
      val measure = summon[Measure is Discernible]

      def word[value](discernible: value is Discernible, value: value): Long =
        Universal.cast[Discernible.Exact[value]](discernible).word(value)

      val acts: List[Int] = List(0, 1, -1, Int.MaxValue, Int.MinValue)
      val scenes: List[Int] = List(0, 1, -1, 32767, -32768)

      val entrances: List[Entrance] = List.build[Entrance]: list =>
        acts.each: act =>
          scenes.each: scene =>
            list.add(Entrance(act, scene.toShort, true))
            list.add(Entrance(act, scene.toShort, false))

      def distinct(lambda: Entrance => Long): Int =
        Set.size(Set.build[Long] { set => entrances.each { entrance => set.add(lambda(entrance)) } })

      test(m"a product of primitives which fit in a word is exact"):
        (entrance.isInstanceOf[Discernible.Exact[?]], measure.isInstanceOf[Discernible.Exact[?]])
      . assert(_ == (true, true))

      test(m"a product of primitives which do not fit is not exact"):
        summon[Scene is Discernible].isInstanceOf[Discernible.Exact[?]]
      . assert(_ == false)

      test(m"different packed products have different words"):
        distinct(word(entrance, _))
      . assert(_ == 50)

      test(m"different packed products have different hashes"):
        distinct(entrance.hash(_))
      . assert(_ == 50)

      test(m"packed products are equal exactly when their fields are"):
        entrances.all: left =>
          entrances.all { right => entrance.equal(left, right) == (left == right) }
      . assert(_ == true)

      test(m"a packed floating-point field is told apart by its bits"):
        ( measure.equal(Measure(1, Float.NaN), Measure(1, Float.NaN)),
          measure.equal(Measure(1, 0.0f), Measure(1, -0.0f)),
          word(measure, Measure(-1, -1.5f)) == word(measure, Measure(-1, -1.5f)),
          word(measure, Measure(-1, 1.5f)) == word(measure, Measure(0, 1.5f)) )
      . assert(_ == (true, false, true, false))

      test(m"a map of packed keys finds each of them and no other"):
        val map = Map.build[Entrance, Int]: map =>
          entrances.each { entrance => map(entrance) = entrance.act }

        ( map.size,
          entrances.all { entrance => map.at(entrance) == entrance.act },
          map.at(Entrance(2, 0, false)) )
      . assert(_ == (50, true, Unset))

    // A map built from `Int` or `Long` keys is a table of primitives. Its class is the one
    // thing only the runtime can say; everything else must be indistinguishable.
    suite(m"Unboxed maps"):
      def unboxed[key, value](map: Map[key, value]): Text =
        layout(map)

      val squares: Map[Int, Int] = Map.build[Int, Int]: map =>
        var index = -500

        while index < 500 do
          map(index*7919) = index*index
          index += 1

      def generic[key: Discernible, value](pairs: List[(key, value)]): Map[key, value] =
        Map.build[key, value] { map => pairs.each { pair => map(pair(0)) = pair(1) } }

      test(m"a map from integers to integers is a table of them"):
        unboxed(squares)
      . assert(_ == t"IntInt")

      test(m"an unboxed map finds every key, zero and the negatives among them"):
        (-500 until 500).forall { index => squares.at(index*7919) == index*index }
      . assert(_ == true)

      test(m"an unboxed map finds no key that was not put in it"):
        (squares.at(1), squares.at(-1), squares.at(Int.MinValue), squares.defines(7919*500))
      . assert(_ == (Unset, Unset, Unset, false))

      test(m"an unboxed map has the size of its keys"):
        (squares.size, Map.keys(squares).size, List.size(Map.values(squares)))
      . assert(_ == (1000, 1000, 1000))

      test(m"an unboxed map equals the literal with the same entries"):
        val built = Map.build[Int, Int] { map => List(0, 1, 2, 3, 4, 5).each { n => map(n) = n*n } }
        val literal = Map(0 -> 0, 1 -> 1, 2 -> 4, 3 -> 9, 4 -> 16, 5 -> 25)
        built == literal && literal == built && Universal.hash(built) == Universal.hash(literal)
      . assert(_ == true)

      test(m"a key written twice to an unboxed map is one key"):
        val map = Map.build[Int, Int]: map =>
          map(0) = 1
          map(7) = 1
          map(0) = 2
          map(7) = 3

        (map.size, map.at(0), map.at(7))
      . assert(_ == (2, 2, 3))

      test(m"the builder of an unboxed map answers what it holds"):
        var seen: (Boolean, Boolean, Boolean, Int) = (false, false, false, 0)

        Map.build[Int, Int]: map =>
          map(0) = 1
          map(9) = 2
          seen = (map.defines(0), map.defines(9), map.defines(8), map.size)

        seen
      . assert(_ == (true, true, false, 2))

      test(m"an empty unboxed build is the empty map"):
        Map.build[Int, Int] { map => () }
      . assert(_ == Map.empty[Int, Int])

      test(m"defining a key on an unboxed map gives a map with them all"):
        import dysasymptotics.linearEdit
        val more = squares.define(1, -1).define(0, -2)
        (more.size, more.at(1), more.at(0), squares.at(1), squares.at(0), more.at(7919))
      . assert(_ == (1001, -1, -2, Unset, 0, 1))

      test(m"omitting a key from an unboxed map leaves the rest"):
        import dysasymptotics.linearEdit
        val fewer = squares.omit(0).omit(7919)
        (fewer.size, fewer.at(0), fewer.at(7919), fewer.at(-7919), squares.size)
      . assert(_ == (998, Unset, Unset, 1, 1000))

      test(m"a map from longs to doubles is a table of them"):
        val map = Map.build[Long, Double]: map =>
          map(0L) = 0.5
          map(Long.MaxValue) = 1.5
          map(Long.MinValue) = -1.5
          map(1L << 40) = 2.5

        (unboxed(map), map.at(0L), map.at(Long.MaxValue), map.at(Long.MinValue), map.at(1L << 40),
            map.at(1L))
      . assert(_ == (t"LongDouble", 0.5, 1.5, -1.5, 2.5, Unset))

      test(m"a map from integers to texts keeps its keys unboxed"):
        val map = Map.build[Int, Text]: map =>
          map(0) = t"Lear"
          map(-1) = t"Kent"
          map(80) = t"Fool"

        (unboxed(map), map.at(0), map.at(-1), map.at(80), map.at(1))
      . assert(_ == (t"IntRef", t"Lear", t"Kent", t"Fool", Unset))

      test(m"a map from longs to integers is a table of them"):
        val map = Map.build[Long, Int] { map => for n <- 0 to 99 do map(n.toLong << 33) = n }
        (unboxed(map), map.size, map.at(5L << 33), map.at(5L))
      . assert(_ == (t"LongInt", 100, 5, Unset))

      test(m"a build which knows its key type only as a parameter is generic"):
        val map = generic(List(1 -> 1, 2 -> 4, 3 -> 9, 4 -> 16, 5 -> 25))
        (unboxed(map) == t"IntInt", map.at(3), map == Map(1 -> 1, 2 -> 4, 3 -> 9, 4 -> 16, 5 -> 25))
      . assert(_ == (false, 9, true))

      test(m"integer keys kept by another instance are not unboxed"):
        given Int is Discernible = Discernible.by[Int] { number => (number%10).toLong }

        val map = Map.build[Int, Int]: map =>
          map(3) = 1
          map(13) = 2

        (unboxed(map) == t"IntInt", map.size, map.at(23))
      . assert(_ == (false, 1, 2))

      test(m"an unboxed map is traversed over every entry"):
        var total = 0L
        squares.stdlib.foreachEntry { (key, value) => total += value }
        total
      . assert(_ == 83333500L)

    suite(m"Unboxed sets"):
      val odds: Set[Int] = Set.build[Int]: set =>
        var index = -500

        while index < 500 do
          set.add(index*2 + 1)
          set.add(index*2 + 1)
          index += 1

      test(m"a set of integers holds each element once"):
        (Set.size(odds), (-500 until 500).forall { index => Set.has(odds, index*2 + 1) })
      . assert(_ == (1000, true))

      test(m"a set of integers holds no element that was not added"):
        (Set.has(odds, 0), Set.has(odds, 2), Set.has(odds, 1001), Set.has(odds, Int.MinValue))
      . assert(_ == (false, false, false, false))

      test(m"a set of integers equals the literal with the same elements"):
        val built = Set.build[Int] { set => List(0, -1, 5, 0, 7).each(set.add(_)) }
        built == Set(0, -1, 5, 7) && Set(0, -1, 5, 7) == built
      . assert(_ == true)

      test(m"a set of integers is updated and combined as any other"):
        val more = Set.insert(Set.insert(odds, 0), 1)
        val both = Set.intersect(odds, Set(1, 2, 3))
        val rest = Set.except(odds, Set(1, 3))
        (Set.size(more), Set.has(more, 0), both == Set(1, 3), Set.size(rest), Set.has(rest, 1))
      . assert(_ == (1001, true, true, 998, false))

      test(m"a set of longs holds zero and the extremes"):
        val set = Set.build[Long]: set =>
          set.add(0L)
          set.add(Long.MaxValue)
          set.add(Long.MinValue)
          set.add(0L)

        (Set.size(set), Set.has(set, 0L), Set.has(set, Long.MaxValue), Set.has(set, 1L))
      . assert(_ == (3, true, true, false))

      test(m"the builder of a set of integers answers what it holds"):
        var seen: (Boolean, Boolean, Int) = (false, false, 0)

        Set.build[Int]: set =>
          set.add(0)
          set.add(9)
          seen = (set.has(0), set.has(8), set.size)

        seen
      . assert(_ == (true, false, 2))

      test(m"the builder of a set cannot outlive its block"):
        demilitarize:
          var later: () => Unit = () => ()
          Set.build[Int] { set => later = () => set.add(1) }
          later()
      . assert(!_.nil)

    suite(m"Unboxed keys of the smaller primitives"):
      def table(collection: Any): Text = layout(collection)
      def keyed[key, value](map: Map[key, value]): Text = table(map.stdlib)
      def held[element](set: Set[element]): Text = table(set.stdlib)

      test(m"a set of integers is a table of them, with no values"):
        held(Set.build[Int] { set => List(3, 0, -3).each(set.add(_)) })
      . assert(_ == t"IntRoster")

      test(m"a map from characters keeps its keys unboxed"):
        val map = Map.build[Char, Text]: map =>
          map('a') = t"Antony"
          map('c') = t"Cleopatra"
          map(0.toChar) = t"nobody"
          map('a') = t"Agrippa"

        (keyed(map), map.size, map.at('a'), map.at('c'), map.at(0.toChar), map.at('b'))
      . assert(_ == (t"CharRef", 3, t"Agrippa", t"Cleopatra", t"nobody", Unset))

      test(m"a map from bytes finds every byte"):
        val map = Map.build[Byte, Int] { map => for n <- -128 to 127 do map(n.toByte) = n }
        (keyed(map), map.size, (-128 to 127).forall { n => map.at(n.toByte) == n })
      . assert(_ == (t"ByteRef", 256, true))

      test(m"a map from shorts finds the extremes and zero"):
        val map = Map.build[Short, Text]: map =>
          map(Short.MinValue) = t"least"
          map(0.toShort) = t"none"
          map(Short.MaxValue) = t"most"

        (keyed(map), map.at(Short.MinValue), map.at(0.toShort), map.at(Short.MaxValue),
            map.at(1.toShort))
      . assert(_ == (t"ShortRef", t"least", t"none", t"most", Unset))

      test(m"a set of characters holds each once"):
        val set = Set.build[Char] { set => t"mississippi".s.foreach(set.add(_)) }
        (held(set), Set.size(set), Set.has(set, 's'), Set.has(set, 'x'))
      . assert(_ == (t"CharRoster", 4, true, false))

      test(m"an unboxed set equals a literal and is traversed whole"):
        val set = Set.build[Long] { set => List(0L, 5L, -5L, 5L).each(set.add(_)) }
        var total = 0L
        Set.iterator(set).foreach { element => total += element + 1 }
        (set == Set(0L, 5L, -5L), Set(0L, 5L, -5L) == set, total, Set.iterator(set).size)
      . assert(_ == (true, true, 3L, 3))

    // A builder held outside a block is a mutable map: written, read, emptied of keys one at
    // a time or all at once, and frozen. Each kind of table is put through the same long,
    // repeatable sequence of operations beside a `java.util.HashMap`, and must agree with it
    // at every step, since removal moves entries about.
    suite(m"Maps and sets filled, read and emptied in place"):
      inline def churned[key: Discernible](steps: Int, range: Int)(inline make: Int => key)
        ( using Map.Shape[key, Int] )
      :   (Boolean, Text) =

        val table = Registry[key, Int]()
        val reference = new java.util.HashMap[key, java.lang.Integer]()
        var state = 88172645463325252L
        var agreed = true
        var step = 0

        while step < steps do
          state ^= state << 13
          state ^= state >>> 7
          state ^= state << 17
          val key = make(((state >>> 8)%range).toInt)
          val choice = ((state >>> 40)%4).toInt

          if choice < 2 then
            table(key) = step
            reference.put(key, java.lang.Integer.valueOf(step))
          else if choice == 2 then
            if table.remove(key) != (reference.remove(key) != null) then agreed = false
          else
            val expected = reference.get(key)
            val wanted: Int = if expected == null then -1 else expected.nn.intValue
            if table.fetch(key, -1) != wanted then agreed = false
            if table.defines(key) != (expected != null) then agreed = false

          if table.size != reference.size then agreed = false
          step += 1

        val frozen = Map.freeze(table)
        var whole = frozen.size == reference.size

        reference.forEach: (key, value) =>
          if Map.at(frozen, key.nn) != value.nn.intValue then whole = false

        (agreed && whole, layout(frozen))

      test(m"an unboxed map of integers agrees with a reference through churn"):
        churned[Int](200000, 300)(_ - 150)
      . assert(_ == (true, t"IntInt"))

      test(m"an unboxed map of integers agrees while it grows"):
        churned[Int](200000, 50000)(_*7919)
      . assert(_ == (true, t"IntInt"))

      test(m"an unboxed map of longs agrees with a reference through churn"):
        churned[Long](200000, 400)(_.toLong << 31)
      . assert(_ == (true, t"LongInt"))

      test(m"an unboxed map of characters agrees with a reference through churn"):
        churned[Char](100000, 120)(_.toChar)
      . assert(_ == (true, t"CharRef"))

      test(m"a boxed map of texts agrees with a reference through churn"):
        churned[Text](200000, 300) { number => ("key-"+number).tt }
      . assert(_(0) == true)

      test(m"a boxed map of a few texts agrees while it stays small"):
        churned[Text](50000, 4) { number => ("key-"+number).tt }
      . assert(_(0) == true)

      test(m"a map kept by a derived instance agrees with a reference"):
        churned[Role](200000, 300) { number => Role("role-"+number, number%3) }
      . assert(_(0) == true)

      test(m"a map which was cleared is as it was when it was made"):
        val table = Registry[Int, Int]()
        for number <- 0 until 1000 do table(number) = number
        val before = (table.size, table.fetch(0, -1), table.fetch(999, -1))
        table.clear()
        val after = (table.size, table.fetch(0, -1), table.defines(999))
        table(7) = 49
        (before, after, table.size, table.fetch(7, -1), Map.freeze(table) == Map(7 -> 49))
      . assert(_ == ((1000, 0, 999), (0, -1, false), 1, 49, true))

      test(m"a map emptied key by key freezes to the empty map"):
        val table = Registry[Text, Int]()
        for number <- 0 until 100 do table(("key-"+number).tt) = number
        for number <- 0 until 100 do table.remove(("key-"+number).tt)
        val frozen = Map.freeze(table)
        (frozen.size, frozen.nil, frozen == Map.empty[Text, Int])
      . assert(_ == (0, true, true))

      test(m"a set filled and emptied in place agrees with a reference"):
        val set = Pool[Int]()
        val reference = new java.util.HashSet[java.lang.Integer]()
        var state = 2463534242L
        var agreed = true

        for step <- 0 until 200000 do
          state ^= state << 13
          state ^= state >>> 7
          state ^= state << 17
          val element = ((state >>> 8)%500).toInt - 250

          if (state >>> 40)%3 == 0 then
            val boxed = java.lang.Integer.valueOf(element)
            if set.remove(element) != reference.remove(boxed) then agreed = false
          else
            set.add(element)
            reference.add(java.lang.Integer.valueOf(element))

          if set.has(element) != reference.contains(java.lang.Integer.valueOf(element))
          then agreed = false
          if set.size != reference.size then agreed = false

        val frozen = Set.freeze(set)
        (agreed, Set.size(frozen) == reference.size, Set.has(frozen, 0) == reference.contains(java.lang.Integer.valueOf(0)))
      . assert(_ == (true, true, true))

      test(m"a set of texts filled and emptied in place agrees too"):
        val set = Pool[Text]()
        for number <- 0 until 100 do set.add(("key-"+number).tt)
        for number <- 0 until 100 by 2 do set.remove(("key-"+number).tt)
        val held = (set.size, set.has(t"key-1"), set.has(t"key-2"))
        set.clear()
        (held, set.size, set.has(t"key-1"))
      . assert(_ == ((50, true, false), 0, false))

      test(m"each visits every entry of a registry once, whatever its table"):
        def visited[key: Discernible](count: Int)(make: Int => key)
          ( using Map.Shape[key, Int] )
        :   (Int, Long) =

          val table = Registry[key, Int]()
          for number <- 0 until count do table(make(number)) = number
          var entries = 0
          var total = 0L

          table.each: (key, value) =>
            entries += 1
            total += value

          (entries, total)

        ( visited[Int](3)(identity), visited[Int](1000)(identity),
          visited[Text](3)(number => ("key-"+number).tt),
          visited[Text](1000)(number => ("key-"+number).tt),
          visited[Role](3)(number => Role("role-"+number, number)),
          visited[Role](1000)(number => Role("role-"+number, number)) )
      . assert(_ == ((3, 3L), (1000, 499500L), (3, 3L), (1000, 499500L), (3, 3L), (1000, 499500L)))

      test(m"establish keeps the first value made for a key"):
        val table = Registry[Text, Int]()
        var made = 0

        def length(text: Text): Int = table.establish(text):
          made += 1
          text.s.length

        (length(t"Hamlet"), length(t"Hamlet"), length(t"Lear"), made, table.size)
      . assert(_ == (6, 6, 4, 2, 2))

      test(m"establish in an unboxed registry"):
        val table = Registry[Int, Int]()
        (table.establish(0)(7), table.establish(0)(8), table.establish(5)(9), table.size)
      . assert(_ == (7, 7, 9, 2))

      test(m"a snapshot is unchanged by later writes to its registry"):
        def snapped[key: Discernible](count: Int)(make: Int => key)
          ( using Map.Shape[key, Int] )
        :   (Int, Int, Boolean) =

          val table = Registry[key, Int]()
          for number <- 0 until count do table(make(number)) = number
          val snapshot = table.snapshot()
          for number <- 0 until count do table(make(number)) = -1
          table(make(count)) = count
          (Map.size(snapshot), table.size, Map.at(snapshot, make(count - 1)) == count - 1)

        ( snapped[Int](3)(identity), snapped[Int](1000)(identity),
          snapped[Text](3)(number => ("key-"+number).tt),
          snapped[Text](1000)(number => ("key-"+number).tt),
          snapped[Role](3)(number => Role("role-"+number, number)),
          snapped[Role](1000)(number => Role("role-"+number, number)) )
      . assert(_ == ((3, 4, true), (1000, 1001, true), (3, 4, true), (1000, 1001, true), (3, 4, true), (1000, 1001, true)))

      test(m"a pool is visited and snapshotted as a registry is"):
        val numbers = Pool[Int]()
        val texts = Pool[Text]()
        for number <- 0 until 100 do numbers.add(number)
        for number <- 0 until 100 do texts.add(("key-"+number).tt)
        var total = 0
        var count = 0
        numbers.each(total += _)
        texts.each(text => count += 1)
        val frozen = (numbers.snapshot(), texts.snapshot())
        numbers.clear()
        texts.clear()
        (total, count, Set.size(frozen(0)), Set.size(frozen(1)), Set.has(frozen(1), t"key-7"))
      . assert(_ == (4950, 100, 100, 100, true))

      test(m"admit says whether an element was new to a pool"):
        val numbers = Pool[Int]()
        val texts = Pool[Text]()
        ( numbers.admit(0), numbers.admit(0), numbers.admit(7), numbers.size,
          texts.admit(t"Lear"), texts.admit(t"Lear"), texts.size )
      . assert(_ == (true, false, true, 2, true, false, 1))

      test(m"probe gives the value kept for a key, or what it was given"):
        val numbers = Registry[Int, Int]()
        val texts = Registry[Text, Int]()
        numbers(0) = 7
        texts(t"Lear") = 80
        ( numbers.probe(0, t"none"), numbers.probe(1, t"none"), texts.probe(t"Lear", t"none"),
          texts.probe(t"Kent", t"none") )
      . assert(_ == (7, t"none", 80, t"none"))

      test(m"keys and values of a registry are copies of what it holds"):
        val numbers = Registry[Int, Int]()
        val texts = Registry[Text, Int]()
        numbers(1) = 10
        numbers(2) = 20
        texts(t"Lear") = 80
        texts(t"Kent") = 48
        val keys = (numbers.keys, texts.keys)
        val values = (numbers.values, texts.values)
        numbers(3) = 30
        texts(t"Fool") = 20

        ( keys, values(0) == List(10, 20) || values(0) == List(20, 10),
          values(1) == List(80, 48) || values(1) == List(48, 80) )
      . assert(_ == ((Set(1, 2), Set(t"Lear", t"Kent")), true, true))

      test(m"a shared registry is lent to a block and read from another"):
        val ages = Registry.Shared[Text, Int]()
        ages(_(t"Lear") = 80)
        ages(_(t"Kent") = 48)
        (ages(_.size), ages(_.fetch(t"Lear", 0)), ages(_.snapshot()))
      . assert(_ == (2, 80, Map(t"Lear" -> 80, t"Kent" -> 48)))

      test(m"a shared registry is written by many threads without loss"):
        val counts = Registry.Shared[Int, Int]()

        val threads = scala.List.tabulate(8): thread =>
          new java.lang.Thread:
            override def run(): Unit =
              var index = 0

              // Bounded by the count.
              while index < 1000 do
                counts { registry => registry(index) = registry.fetch(index, 0) + 1 }
                index += 1

        threads.foreach(_.start())
        threads.foreach(_.join())
        var total = 0
        counts(_.each { (index, count) => total += count })
        (counts(_.size), total)
      . assert(_ == (1000, 8000))

      test(m"a shared registry cannot leave its block"):
        demilitarize:
          val ages = Registry.Shared[Text, Int]()
          val escaped = ages(registry => registry)
      . assert(!_.nil)

      test(m"a block which enters its own shared registry fails"):
        val ages = Registry.Shared[Text, Int]()

        try ages(outer => ages(_.size)) catch
          case error: java.lang.IllegalStateException => -1
      . assert(_ == -1)

      test(m"a shared pool admits each element once"):
        val seen = Pool.Shared[Text]()
        (seen(_.admit(t"Lear")), seen(_.admit(t"Lear")), seen(_.snapshot()))
      . assert(_ == (true, false, Set(t"Lear")))

      test(m"a register keeps its keys in the order each was first written"):
        val ages = Register[Text, Int]()
        ages(t"Lear") = 80
        ages(t"Kent") = 48
        ages(t"Fool") = 20
        ages(t"Lear") = 81
        (ages.keys, ages.values, ages.size, ages.fetch(t"Kent", 0), ages.defines(t"Edgar"))
      . assert(_ == (List(t"Lear", t"Kent", t"Fool"), List(81, 48, 20), 3, 48, false))

      test(m"a register closes the gaps its removals leave"):
        val squares = Register[Int, Int]()
        var index = 0

        // Bounded by the count.
        while index < 100 do
          squares(index) = index*index
          index += 1

        index = 0

        // Bounded by the count.
        while index < 100 do
          if index%10 != 0 then squares.remove(index)
          index += 1

        squares(5) = 25

        ( squares.keys, squares.fetch(90, 0), squares.fetch(91, -1), squares.size,
          squares.remove(91) )
      . assert(_ == (List(0, 10, 20, 30, 40, 50, 60, 70, 80, 90, 5), 8100, -1, 11, false))

      test(m"a register's snapshot is a ledger in its order, and a copy"):
        val ages = Register[Text, Int]()
        ages(t"Lear") = 80
        ages(t"Kent") = 48
        val ledger = ages.snapshot()
        ages(t"Fool") = 20
        ages.clear()
        (ledger == Ledger(t"Lear" -> 80, t"Kent" -> 48), ages.size, ages.establish(t"Fool")(20))
      . assert(_ == (true, 0, 20))

      test(m"each visits a register in order"):
        val ages = Register[Text, Int]()
        ages(t"Lear") = 80
        ages(t"Kent") = 48
        ages.remove(t"Lear")
        ages(t"Lear") = 81
        var seen: scala.List[Text] = scala.Nil
        ages.each { (name, age) => seen = name :: seen }
        seen
      . assert(_ == scala.List(t"Lear", t"Kent"))

      test(m"a shared register is lent to a block"):
        val ages = Register.Shared[Text, Int]()
        ages(_(t"Lear") = 80)
        ages(_(t"Kent") = 48)
        ages(_.keys)
      . assert(_ == List(t"Lear", t"Kent"))

      test(m"pull removes an entry and gives its value, and claim writes once"):
        val ages = Registry[Text, Int]()
        val order = Register[Int, Int]()
        ages(t"Lear") = 80
        order(1) = 10

        ( ages.pull(t"Lear", -1), ages.pull(t"Lear", -1), ages.size, ages.claim(t"Kent", 48),
          ages.claim(t"Kent", 49), ages.fetch(t"Kent", 0), order.pull(1, -1), order.pull(1, -1),
          order.claim(2, 20), order.claim(2, 21), order.keys )
      . assert(_ == (80, -1, 0, true, false, 48, 10, -1, true, false, List(2)))

      test(m"a map literal finds its keys by their instance"):
        val nan = Weight(Double.NaN)
        val zeros = Map(Weight(0.0) -> 1, Weight(-0.0) -> 2)
        val weights = Map(nan -> 1, Weight(1.0) -> 2)
        (Map.defines(weights, Weight(Double.NaN)), Map.size(zeros), Map.read(zeros, Weight(-0.0)))
      . assert(_ == (true, 2, 2))

      test(m"an empty map keeps the keys it is given by their instance"):
        val empty: Map[Weight, Int] = Map()
        val one = Map.define(empty, Weight(Double.NaN), 1)
        val two = Map.define(Map.define(one, Weight(Double.NaN), 2), Weight(0.0), 3)
        val three = Map.define(two, Weight(-0.0), 4)

        ( Map.size(one), Map.size(two), Map.size(three), Map.read(three, Weight(Double.NaN)),
          Map.size(Map.omit(three, Weight(Double.NaN))) )
      . assert(_ == (1, 2, 3, 2, 2))

      test(m"a map made from pairs or another map is kept by the instance"):
        val pairs = scala.List(Weight(Double.NaN) -> 1, Weight(Double.NaN) -> 2, Weight(0.0) -> 3)
        val made = Map.from(pairs)
        val again = Map.from(Map.iterator(made))
        val universal = Map.from(scala.collection.immutable.Map(pairs*))
        (Map.size(made), Map.read(made, Weight(Double.NaN)), Map.size(again), Map.size(universal))
      . assert(_ == (2, 2, 2, 2))

      test(m"concatenated maps keep their keys by the instance"):
        val left = Map(Weight(Double.NaN) -> 1, Weight(0.0) -> 2)
        val right = Map(Weight(Double.NaN) -> 3, Weight(-0.0) -> 4)
        val both = Map.concat(left, right)
        (Map.size(both), Map.read(both, Weight(Double.NaN)), Map.read(both, Weight(0.0)))
      . assert(_ == (3, 3, 2))

      test(m"a set literal and an empty set keep their elements by the instance"):
        val nan = Weight(Double.NaN)
        val literal = Set(nan, Weight(Double.NaN), Weight(0.0), Weight(-0.0))
        val empty: Set[Weight] = Set()
        val grown = Set.insert(Set.insert(empty, nan), Weight(Double.NaN))
        (Set.size(literal), Set.has(literal, Weight(Double.NaN)), Set.size(grown))
      . assert(_ == (3, true, 1))

      test(m"a set of other elements is gathered by their instance"):
        val numbers = Set(1, 2, 3)
        val weights = Set.map(numbers, number => Weight(if number < 3 then Double.NaN else 0.0))
        (Set.size(weights), Set.has(weights, Weight(Double.NaN)))
      . assert(_ == (2, true))

      test(m"a list has an element, and loses the elements of another, by the instance"):
        val weights = List(Weight(Double.NaN), Weight(0.0), Weight(Double.NaN), Weight(1.0))
        val others = List(Weight(Double.NaN), Weight(-0.0), Weight(1.0))

        ( List.has(weights, Weight(Double.NaN)), List.has(weights, Weight(-0.0)),
          List.except(weights, others) == List(Weight(0.0), Weight(Double.NaN)),
          List.intersect(weights, others) == List(Weight(Double.NaN), Weight(1.0)) )
      . assert(_ == (true, false, true, true))

      test(m"a sequence and a chain intersect by the instance"):
        val nan = Weight(Double.NaN)
        val sequence = Sequence.intersect(Sequence(nan, Weight(1.0)), Sequence(Weight(Double.NaN)))
        val chain = Chain.except(Chain(nan, Weight(1.0), nan), Chain(Weight(Double.NaN)))
        (sequence == Sequence(nan), chain == Chain(Weight(1.0), nan))
      . assert(_ == (true, true))

      test(m"a frozen builder cannot be written to again"):
        demilitarize:
          val table = Registry[Int, Int]()
          val frozen = Map.freeze(table)
          table(1) = 2
      . assert(!_.nil)

      test(m"== compares a derived type by its instance"):
        (Weight(Double.NaN) == Weight(Double.NaN), Weight(0.0) == Weight(-0.0))
      . assert(_ == (true, false))

      test(m"!= is the negation of =="):
        (Weight(Double.NaN) != Weight(Double.NaN), Weight(1.0) != Weight(2.0))
      . assert(_ == (false, true))

      test(m"== is the same comparison either way round"):
        val first: Lineage = Heir("Hal", Founder)
        val second = Heir("Hal", Founder)
        (first == second, second == first)
      . assert(_ == (true, true))

      test(m"== on integers of different widths widens the narrower"):
        val byte: Byte = 7
        val short: Short = 7
        (byte == 7, short == byte, 'a' == 97, 7L == 7)
      . assert(_ == (true, true, true, true))

      test(m"a comparison with null narrows the type"):
        val text: String | Null = "Hal"
        if text != null then text.length else 0
      . assert(_ == 3)

      test(m"== on two lists compares their elements by their instances"):
        List(Weight(Double.NaN)) == List(Weight(Double.NaN))
      . assert(_ == true)

      test(m"a Double has no =="):
        demilitarize:
          1.0 == 1.0
      . assert(!_.nil)

      test(m"a Float has no !="):
        demilitarize:
          1.0f != 1.0f
      . assert(!_.nil)

      test(m"a hash is not a member of a value"):
        demilitarize:
          "Hal".hashCode
      . assert(!_.nil)

      test(m"== on the unit value needs no evidence but its own"):
        (() == (), List(()) == List(()))
      . assert(_ == (true, true))

    // The same entries in every layout a map, a set or a ledger has, at sizes either side of
    // each change of layout: a packed table of up to four entries, and hashed tables beyond.
    suite(m"Every layout, at every size"):
      val sizes = scala.List(0, 1, 4, 5, 64, 1000)

      // The universal `equals` and `hashCode` of two tables, which any layout must answer as
      // any other does: it is what a table is compared by as a part of some other value.
      def alike(left: Any, right: Any): Boolean =
        Equatable.Universal.equal(left, right)
        && Equatable.Universal.hash(left) == Equatable.Universal.hash(right)

      def numeral(index: Int): Text = java.lang.String.valueOf(index).nn.tt

      def filled[key: Discernible](from: Int, until: Int)(key: Int => key): Map[key, Int] =
        Map.build[key, Int]: map =>
          var index = from

          while index < until do
            map(key(index)) = index*3
            index += 1

      // The same entries, put in last to first.
      def reversed[key: Discernible](count: Int)(key: Int => key): Map[key, Int] =
        Map.build[key, Int]: map =>
          var index = count - 1

          while index >= 0 do
            map(key(index)) = index*3
            index -= 1

      // Made with the types known, which is what makes a table of primitives of it.
      def unboxed(from: Int, until: Int): Map[Int, Int] = Map.build[Int, Int]: map =>
        var index = from

        while index < until do
          map(index*7919 - 3) = index*3
          index += 1

      // A map read through a perfect hash of its keys' digests, by the instance it keeps them by.
      def interpreted[key: Discernible as instance](from: Int, until: Int)(key: Int => key)
      :   Map[key, Int] =

        val plain = filled(from, until)(key)
        val digests = scala.Array.tabulate(until - from) { index => instance.digest(key(from + index)) }
        val hash = if until == from then null else PerfectHash.search(digests, 1)

        if hash == null then plain else
          Map.discerned(plain, hash.capacity, instance): (slots, words, discernible) =>
            val layout =
              proscenium.PerfectMap.Layout(slots, words, until - from, proscenium.PerfectMap.tabled())

            new Interpreted[key, Int](layout, hash, discernible)

      def perfect(from: Int, until: Int): Map[Text, Int] = interpreted(from, until)(numeral)

      def digested(from: Int, until: Int): Map[Role, Int] =
        interpreted(from, until) { index => Role("Lear", index) }

      def checked[key]
        ( name: Text, key: Int -> key )
        ( make: (Int, Int) -> Map[key, Int] )
        ( using key is Discernible, Map[key, Int] is Discernible )
      :   Unit =

        val same = summon[Map[key, Int] is Discernible]

        sizes.foreach: count =>
          val map = make(0, count)
          val other = reversed(count)(key)

          test(m"$name of $count: every key is found, and no other"):
            ( Map.size(map), (0 until count).forall { index => Map.probe(map, key(index), -1) == index*3 },
              Map.defines(map, key(count)), Map.probe(map, key(-1), -1), Set.size(Map.keys(map)),
              Map.iterator(map).size )
          . assert(_ == (count, true, false, -1, count, count))

          test(m"$name of $count: defining a key leaves the original as it was"):
            val grown = Map.define(map, key(count), -5)
            val changed = Map.define(map, key(0), -7)

            ( Map.size(grown), Map.probe(grown, key(count), -1), Map.size(map),
              Map.defines(map, key(count)), Map.probe(changed, key(0), -1),
              Map.size(changed) == count.max(1), Map.probe(map, key(0), -1) == (if count == 0 then -1 else 0),
              (0 until count).forall { index => Map.probe(grown, key(index), -1) == index*3 } )
          . assert(_ == (count + 1, -5, count, false, -7, true, true, true))

          test(m"$name of $count: omitting a key leaves the original as it was"):
            val shrunk = Map.omit(map, key(count/2))
            val untouched = Map.omit(map, key(count))

            ( Map.size(shrunk) == (count - 1).max(0), Map.defines(shrunk, key(count/2)),
              Map.size(map), Map.defines(map, key(count/2)) == (count > 0), Map.size(untouched),
              (0 until count).forall { index => index == count/2 || Map.probe(shrunk, key(index), -1) == index*3 } )
          . assert(_ == (true, false, count, true, count, true))

          test(m"$name of $count: joined to another, the other's values are kept"):
            val right = Map.build[key, Int]: right =>
              var index = count/2

              while index < count + 3 do
                right(key(index)) = -index
                index += 1

            val both = Map.concat(map, right)

            ( Map.size(both), Map.size(map), Map.size(right),
              (0 until count/2).forall { index => Map.probe(both, key(index), -1) == index*3 },
              (count/2 until count + 3).forall { index => Map.probe(both, key(index), 1) == -index },
              (0 until count).forall { index => Map.probe(map, key(index), -1) == index*3 } )
          . assert(_ == (count + 3, count, count + 3 - count/2, true, true, true))

          test(m"$name of $count: equal to a map of the same entries, and hashed as it is"):
            val less = Map.omit(other, key(0))
            val different = Map.define(other, key(0), 1)

            ( same.equal(map, other), same.equal(other, map), same.hash(map) == same.hash(other),
              alike(map, other), alike(other, map), same.equal(map, different),
              count > 0 && same.equal(map, less), alike(map, different) )
          . assert(_ == (true, true, true, true, true, false, false, false))

          test(m"$name of $count: its stdlib view agrees with it, and is edited apart from it"):
            val view = views(map)
            val grown = view.updated(key(count), -5)
            val shrunk = view.removed(key(0))

            ( ( view.size,
                (0 until count).forall { index => view.get(key(index)) == scala.Some(index*3) },
                view.get(key(count)) == scala.None, view.iterator.size, view == views(other),
                views(other) == view ),
              ( grown.size, grown(key(count)), Map.size(map), Map.defines(map, key(count)),
                shrunk.size == (count - 1).max(0), Map.defines(map, key(0)) == (count > 0),
                Map.size(Map.from(view)) ) )
          . assert:
              _ == ( (count, true, true, count, true, true),
                     (count + 1, -5, count, false, true, true, count) )

      def views[key, value](map: Map[key, value]): scala.collection.immutable.Map[key, value] =
        map.stdlib

      checked[Int](t"an unboxed map", _*7919 - 3)(unboxed)
      checked[Text](t"a flat map", numeral)(filled(_, _)(numeral))
      checked[Role](t"a map kept by an instance", index => Role("Lear", index)): (from, until) =>
        filled(from, until) { index => Role("Lear", index) }
      checked[Text](t"a perfect map", numeral)(perfect)
      checked[Role](t"a perfect map kept by an instance", index => Role("Lear", index))(digested)

      test(m"each layout is the one it is meant to be"):
        ( layout(unboxed(0, 64)), layout(filled(0, 4)(numeral)), layout(filled(0, 64)(numeral)),
          layout(filled(0, 64) { index => Role("Lear", index) }), layout(perfect(0, 64)),
          layout(digested(0, 64)), layout(Ledger(1 -> 2)) )
      . assert:
          _ == ( t"IntInt", t"FlatMap", t"FlatMap", t"DiscernedMap", t"Interpreted", t"Interpreted",
                 t"OrderedTable" )

      def ordered(from: Int, until: Int): Ledger[Text, Int] = Ledger.build[Text, Int]: ledger =>
        var index = until - 1

        while index >= from do
          ledger(numeral(index)) = index*3
          index -= 1

      // The keys of a ledger written last to first, as `ordered` writes them.
      def descending(from: Int, until: Int): scala.List[Text] =
        (from until until).reverse.map(numeral).toList

      def keys[value](ledger: Ledger[Text, value]): scala.List[Text] =
        Ledger.iterator(ledger).map(_(0)).toList

      sizes.foreach: count =>
        val ledger = ordered(0, count)

        test(m"a ledger of $count: every key is found, in the order it was written"):
          ( Ledger.size(ledger), keys(ledger) == descending(0, count),
            (0 until count).forall { index => Ledger.read(ledger, numeral(index)) == index*3 },
            Ledger.defines(ledger, numeral(count)) )
        . assert(_ == (count, true, true, false))

        test(m"a ledger of $count: a new key goes last, and one defined again stays put"):
          val grown = Ledger.define(ledger, numeral(count), -5)
          val changed = Ledger.define(grown, numeral(count/2), -7)

          ( keys(grown) == descending(0, count) :+ numeral(count), keys(changed) == keys(grown),
            Ledger.read(changed, numeral(count/2)), Ledger.size(ledger),
            Ledger.defines(ledger, numeral(count)), keys(ledger) == descending(0, count),
            count == 0 || Ledger.read(grown, numeral(count/2)) == (count/2)*3 )
        . assert(_ == (true, true, -7, count, false, true, true))

        test(m"a ledger of $count: omitting a key keeps the others in their order"):
          val shrunk = Ledger.omit(ledger, numeral(count/2))
          val again = Ledger.define(shrunk, numeral(count/2), 1)
          val rest = descending(0, count).filter(_.s != numeral(count/2).s)

          ( keys(shrunk) == rest, Ledger.size(ledger), keys(ledger) == descending(0, count),
            keys(again) == rest :+ numeral(count/2) )
        . assert(_ == (true, count, true, true))

        test(m"a ledger of $count: joined to another, new keys follow in the other's order"):
          val right = ordered(count/2, count + 3)
          val both = Ledger.concat(ledger, right)
          val added = descending(count, count + 3)

          ( keys(both) == descending(0, count) ++ added, Ledger.size(ledger),
            (count/2 until count + 3).forall { index => Ledger.read(both, numeral(index)) == index*3 } )
        . assert(_ == (true, count, true))

        test(m"a ledger of $count: equal to one in the same order, and to no other"):
          val same = summon[Ledger[Text, Int] is Discernible]
          val again = ordered(0, count)
          val first = numeral(count - 1)
          val moved = Ledger.define(Ledger.omit(ledger, first), first, (count - 1)*3)

          ( same.equal(ledger, again), same.hash(ledger) == same.hash(again),
            alike(ledger, again), same.equal(ledger, moved) == (count == 1) )
        . assert(_ == (true, true, true, true))

        test(m"a ledger of $count: its stdlib view is in its order, and is edited apart"):
          val view: scala.collection.immutable.SeqMap[Text, Int] = ledger.stdlib
          val grown = view.updated(numeral(count), -5)

          ( view.size, view.keysIterator.toList == descending(0, count),
            grown.keysIterator.toList == descending(0, count) :+ numeral(count), Ledger.size(ledger),
            keys(Ledger.from(view)) == descending(0, count) )
        . assert(_ == (count, true, true, count, true))

      def gathered[element: Discernible](from: Int, until: Int)(element: Int => element)
      :   Set[element] =

        Set.build[element]: set =>
          var index = from

          while index < until do
            set.add(element(index))
            index += 1

      def gatherings[element]
        ( name: Text, element: Int -> element )
        ( make: (Int, Int) -> Set[element] )
        ( using element is Discernible, Set[element] is Discernible )
      :   Unit =

        val same = summon[Set[element] is Discernible]

        sizes.foreach: count =>
          val set = make(0, count)

          test(m"$name of $count: every element is found, and edits leave it as it was"):
            val grown = Set.insert(set, element(count))
            val both = Set.concat(set, gathered(count/2, count + 3)(element))
            val fewer = Set.except(set, gathered(0, count/2)(element))
            val shared = Set.intersect(set, gathered(count/2, count + 3)(element))

            ( Set.size(set), (0 until count).forall { index => Set.has(set, element(index)) },
              Set.has(set, element(count)), Set.size(grown), Set.has(grown, element(count)),
              Set.size(both), Set.size(fewer), Set.size(shared), Set.iterator(set).size )
          . assert(_ == (count, true, false, count + 1, true, count + 3, count - count/2, count - count/2, count))

          test(m"$name of $count: equal to a set of the same elements, as its view is"):
            val other = Set.build[element]: other =>
              var index = count - 1

              while index >= 0 do
                other.add(element(index))
                index -= 1

            val view: scala.collection.immutable.Set[element] = set.stdlib
            val grown = view.incl(element(count))

            ( same.equal(set, other), same.hash(set) == same.hash(other),
              alike(set, other), view == other.stdlib, view.size, grown.size,
              Set.size(set), Set.size(Set.from(view)) )
          . assert(_ == (true, true, true, true, count, count + 1, count, count))

      def roster(from: Int, until: Int): Set[Int] = Set.build[Int]: set =>
        var index = from

        while index < until do
          set.add(index*7919 - 3)
          index += 1

      gatherings[Int](t"an unboxed set", _*7919 - 3)(roster)
      gatherings[Text](t"a set", numeral)(gathered(_, _)(numeral))

      gatherings[Role](t"a set kept by an instance", index => Role("Lear", index)): (from, until) =>
        gathered(from, until) { index => Role("Lear", index) }

      test(m"each layout of a set is the one it is meant to be"):
        ( layout(roster(0, 64)), layout(gathered(0, 64)(numeral)),
          layout(gathered(0, 64) { index => Role("Lear", index) }) )
      . assert(_ == (t"IntRoster", t"KeyedSet", t"KeyedSet"))

      test(m"a frozen registry cannot be written to again"):
        demilitarize:
          val registry = Registry[Text, Int]()
          val frozen = Map.freeze(registry)
          registry(t"Lear") = 80
      . assert(!_.nil)

      test(m"a frozen pool cannot be added to again"):
        demilitarize:
          val pool = Pool[Text]()
          val frozen = Set.freeze(pool)
          pool.add(t"Lear")
      . assert(!_.nil)

      test(m"a frozen register cannot be written to again"):
        demilitarize:
          val register = Register[Text, Int]()
          val frozen = Ledger.freeze(register)
          register(t"Lear") = 80
      . assert(!_.nil)

      test(m"a frozen buffer cannot be added to again"):
        demilitarize:
          val buffer = Buffer[Text]()
          val frozen = Sequence.freeze(buffer)
          buffer.add(t"Lear")
      . assert(!_.nil)

      test(m"a buffer cannot be written through a reference which is not exclusive"):
        demilitarize:
          def crown(buffer: Buffer[Text]): Unit = buffer.add(t"Lear")
      . assert(!_.nil)

      test(m"the buffer lent to a block cannot leave it"):
        demilitarize:
          var escaped: Buffer[Text]^ = Buffer[Text]()
          val sequence = Sequence.build[Text] { buffer => escaped = buffer }
      . assert(!_.nil)

      test(m"a buffer is written in place and frozen without a copy"):
        val buffer = Buffer[Text]()
        buffer.add(t"Kent")
        buffer.add(t"Edgar")
        buffer.prepend(t"Lear")
        buffer(1) = t"Cordelia"
        buffer.insert(2, t"Regan")
        val size = buffer.size
        val third = buffer.read(2)
        val frozen = Sequence.freeze(buffer)
        (size, third, frozen == Sequence(t"Lear", t"Cordelia", t"Regan", t"Edgar"))
      . assert(_ == (4, t"Regan", true))

      test(m"a buffer of any small size holds what it was given, in order"):
        (0 to 70).forall: size =>
          val words = Buffer[Text]()
          val numbers = Buffer[Int]()
          val either = Buffer[Int | Text]()

          for number <- 0 until size do
            words.add(numeral(number))
            numbers.add(number*7919)
            either.add(if number == size/2 then numeral(number) else number)

          val target = new scala.Array[Int](size + 2)
          numbers.copy(target, 1)

          words.size == size && numbers.size == size && either.size == size
          && (0 until size).forall: index =>
            words.read(index) == numeral(index) && numbers.read(index) == index*7919
            && target(index + 1) == index*7919
            && either.read(index) == (if index == size/2 then numeral(index) else index)
      . assert(_ == true)

      test(m"a small buffer which is emptied is filled again, and frozen as it stands"):
        (0 to 70).forall: size =>
          val words = Buffer[Text]()
          val numbers = Buffer[Int]()

          for round <- 0 to 2 do
            words.clear()
            numbers.clear()

            for number <- 0 until size + round do
              words.add(numeral(number + round))
              numbers.add(number + round)

          val early = numbers.snapshot()
          numbers.add(-1)
          words.add(t"Lear")
          val last = if size + 2 > 0 then words.pull() else t""
          val frozen = Sequence.freeze(words)
          val counted = Sequence.freeze(numbers)

          last == t"Lear" && Sequence.size(frozen) == size + 2 && Sequence.size(early) == size + 2
          && Sequence.size(counted) == size + 3 && Sequence.at(counted, size + 2) == -1
          && (0 until size + 2).forall: index =>
            Sequence.at(frozen, index) == numeral(index + 2) && Sequence.at(early, index) == index + 2
            && Sequence.at(counted, index) == index + 2
      . assert(_ == true)

      test(m"a buffer is read past either end as an absence"):
        val buffer = Buffer[Int]()
        for number <- 1 to 40 do buffer.add(number)
        (buffer.probe(-1, t"none"), buffer.probe(0, t"none"), buffer.probe(39, t"none"),
            buffer.probe(40, t"none"))
      . assert(_ == (t"none", 1, 40, t"none"))

      test(m"a snapshot of a buffer is not reached by later writes"):
        val buffer = Buffer[Int]()
        for number <- 1 to 100 do buffer.add(number)
        val before = buffer.snapshot()
        buffer(49) = 0
        buffer.add(101)
        val after = Sequence.freeze(buffer)
        (Sequence.size(before), Sequence.at(before, 49), Sequence.size(after), Sequence.at(after, 49))
      . assert(_ == (100, 50, 101, 0))

      test(m"a thawed sequence is edited in place, and the original is unchanged"):
        val court = Sequence.from(1 to 2000)
        val buffer = Sequence.thaw(court)
        buffer(1000) = 0
        buffer.add(2001)
        val removed = buffer.remove(0)
        val later = Sequence.freeze(buffer)

        ( Sequence.size(court), Sequence.at(court, 1000), Sequence.at(court, 0), removed,
          Sequence.size(later), Sequence.at(later, 999), Sequence.at(later, 1999) )
      . assert(_ == (2000, 1001, 1, 1, 2000, 0, 2001))

      test(m"a sequence of integers is kept unboxed, and one of text is not"):
        val numbers = Sequence.from(1 to 100)
        val words = Sequence(t"Lear", t"Kent")
        (Sequence.unboxed(numbers), Sequence.unboxed(words), Sequence.unboxed(Sequence.map(numbers, _.toLong)))
      . assert(_ == (true, false, true))

      test(m"a sequence of integers widened and given text reads as it should"):
        val numbers: Sequence[Int] = Sequence.from(1 to 40)
        val mixed: Sequence[Int | Text] = Sequence.append[Int | Text](numbers, t"Lear")
        (Sequence.size(mixed), Sequence.at(mixed, 39), Sequence.at(mixed, 40), Sequence.unboxed(numbers))
      . assert(_ == (41, 40, t"Lear", true))

      test(m"a snapshot is a copy, which later writes do not reach"):
        val registry = Registry[Text, Int]()
        registry(t"Lear") = 80
        val before = registry.snapshot()
        registry(t"Kent") = 48
        registry(t"Lear") = 81
        val after = Map.freeze(registry)
        (Map.size(before), Map.probe(before, t"Lear", -1), Map.size(after), Map.probe(after, t"Lear", -1))
      . assert(_ == (1, 80, 2, 81))

    suite(m"Single edits and thawing"):
      test(m"defining one key of a map is refused without its gate"):
        demilitarize:
          val map: Map[Text, Int] = Map(t"Lear" -> 80).define(t"Kent", 48)
        . map(_.message)
      . assert(!_.nil)

      test(m"defining one key of a map compiles once the gate is imported"):
        demilitarize:
          import dysasymptotics.linearEdit
          val map: Map[Text, Int] = Map(t"Lear" -> 80).define(t"Kent", 48)
        . map(_.message)
      . assert(_.nil)

      test(m"adding one element to a set is refused without its gate"):
        demilitarize:
          val set: Set[Int] = Set(2, 3, 5) :+ 7
        . map(_.message)
      . assert(!_.nil)

      test(m"appending to a list is not enabled by the size gate"):
        demilitarize:
          import dysasymptotics.linearSize
          val list: List[Int] = List(2, 3, 5) :+ 7
        . map(_.message)
      . assert(!_.nil)

      test(m"a thawed map is edited in place, and the original is unchanged"):
        val court = Map(t"Lear" -> 80, t"Kent" -> 48)
        val registry = Map.thaw(court)
        registry(t"Edgar") = 29
        registry(t"Lear") = 81
        val later = Map.freeze(registry)

        ( Map.size(court), Map.probe(court, t"Lear", -1), Map.size(later),
          Map.probe(later, t"Lear", -1), Map.probe(later, t"Kent", -1) )
      . assert(_ == (2, 80, 3, 81, 48))

      test(m"a thawed set is edited in place, and the original is unchanged"):
        val primes = Set(2, 3, 5)
        val pool = Set.thaw(primes)
        pool.put(7)
        val later = Set.freeze(pool)
        (Set.size(primes), Set.has(primes, 7), Set.size(later), Set.has(later, 7), Set.has(later, 2))
      . assert(_ == (3, false, 4, true, true))

      test(m"a thawed ledger keeps its order, and the original is unchanged"):
        val court = Ledger(t"Lear" -> 80, t"Kent" -> 48)
        val register = Ledger.thaw(court)
        register(t"Edgar") = 29
        val later = Ledger.freeze(register)
        (Ledger.defines(court, t"Edgar"), later.to[List].map(_(0)))
      . assert(_ == (false, List(t"Lear", t"Kent", t"Edgar")))

    // EXPERIMENT (branch `tuple-literals`): a collection written as a tuple where its type is
    // expected, by the conversions of `proscenium.Written`.
    suite(m"Collections written as tuples"):
      test(m"a tuple is a list where a list is expected"):
        val ages: List[Int] = (80, 48, 29)
        ages
      . assert(_ == List(80, 48, 29))

      test(m"a tuple is a sequence where a sequence is expected"):
        val ages: Sequence[Int] = (80, 48, 29)
        ages.to[List]
      . assert(_ == List(80, 48, 29))

      test(m"a tuple is a set, and an element given twice is in it once"):
        val court: Set[Text] = (t"Lear", t"Kent", t"Lear")
        (Set.size(court), Set.has(court, t"Kent"))
      . assert(_ == (2, true))

      test(m"a list written as a tuple is known not to be empty"):
        val ages: List[Int] & Populated = (80, 48)
        ages.head
      . assert(_ == 80)

      test(m"a literal number is widened to the element type"):
        val lines: List[Long] = (80, 48)
        lines
      . assert(_ == List(80L, 48L))

      test(m"a tuple in a tuple is a list in a list"):
        val scenes: List[List[Int]] = ((1, 2), (3, 4, 5), ())
        scenes
      . assert(_ == List(List(1, 2), List(3, 4, 5), List()))

      test(m"each element is evaluated once"):
        var entrances = 0

        def enter(): Int =
          entrances += 1
          entrances

        val order: List[Int] = (enter(), enter(), enter())
        (order, entrances)
      . assert(_ == (List(1, 2, 3), 3))

      test(m"a tuple of more than twenty-two elements is a list"):
        val lines: List[Int] =
          (1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22, 23, 24)

        lines.stdlib.sum
      . assert(_ == 300)

      test(m"a pair which is itself an element is the one element of a list"):
        val cast: List[(Text, Int)] = (t"Lear", 80)
        cast
      . assert(_ == List((t"Lear", 80)))

      test(m"the arguments of a method which takes one list are not that list"):
        demilitarize:
          def eldest(ages: List[Int]): Int = ages.stdlib.max
          eldest(80, 48, 29)
        . map(_.message).exists(_.contains("Required"))
      . assert(_ == true)

      test(m"a tuple written as the argument of a method which takes one list is that list"):
        def eldest(ages: List[Int]): Int = ages.stdlib.max
        eldest((80, 48, 29))
      . assert(_ == 80)

      test(m"entries written as a tuple are a map"):
        val ages: Map[Text, Int] = (t"Lear" -> 80, t"Kent" -> 48)
        (Map.size(ages), Map.probe(ages, t"Kent", -1), Map.probe(ages, t"Fool", -1))
      . assert(_ == (2, 48, -1))

      test(m"a map whose keys are literals is laid out as a fixed map is"):
        val names: Map[Int, Text] = (1 -> t"one", 2 -> t"two", 3 -> t"three")
        (Map.size(names), Map.probe(names, 2, t""), Map.probe(names, 4, t""))
      . assert(_ == (3, t"two", t""))

      test(m"a map with a key which is not a literal is an ordinary map"):
        val fool = t"Fool"
        val ages: Map[Text, Long] = (fool -> 30, t"Edgar" -> 29)
        (Map.probe(ages, t"Fool", -1L), Map.probe(ages, t"Edgar", -1L))
      . assert(_ == (30L, 29L))

      test(m"one entry is a map of one entry"):
        val ages: Map[Text, Int] = (t"Lear" -> 80)
        (Map.size(ages), Map.probe(ages, t"Lear", -1))
      . assert(_ == (1, 80))

      test(m"entries written as a tuple are a ledger in the order written"):
        val ages: Ledger[Text, Int] = (t"Lear" -> 80, t"Kent" -> 48, t"Edgar" -> 29)
        ages.to[List].map(_(0))
      . assert(_ == List(t"Lear", t"Kent", t"Edgar"))

      test(m"the unit value written out is an empty list, set and map"):
        val ages: List[Int] = ()
        val court: Set[Text] = ()
        val roles: Map[Text, Int] = ()
        (ages, Set.size(court), Map.size(roles))
      . assert(_ == (List(), 0, 0))

      test(m"a value of `Unit` which is not written `()` is not an empty list"):
        demilitarize:
          def note(line: Text): Unit = ()
          def lines: List[Int] = note(t"Exit, pursued by a bear")
        . map(_.message).exists(_.contains("Required"))
      . assert(_ == true)

      test(m"an `if` without an `else` is not an empty list"):
        demilitarize:
          def lines(aside: Boolean, spoken: List[Int]): List[Int] = if aside then spoken
        . map(_.message).exists(_.contains("Required"))
      . assert(_ == true)

      test(m"a tuple with an element of the wrong type is not a list"):
        demilitarize:
          val ages: List[Int] = (80, t"Kent", 29)
        . map(_.message).exists(_.contains("Required"))
      . assert(_ == true)

      test(m"one value in parentheses is not a list"):
        demilitarize:
          val ages: List[Int] = (80)
        . map(_.message).exists(_.contains("Required"))
      . assert(_ == true)

      test(m"a lambda in a tuple has no parameter type to be inferred from the list's"):
        demilitarize:
          val changes: List[Int => Int] = (_ + 1, _ * 2)
        . map(_.message).exists(_.contains("Missing parameter type"))
      . assert(_ == true)

      test(m"a capability does not pass into a list of pure functions"):
        demilitarize:
          class Stage extends scala.caps.SharedCapability { def enter(): Int = 1 }
          def leak(stage: Stage): List[() -> Int] = (() => stage.enter(), () => 2)
        . map(_.message).exists(_.contains("cannot flow into capture set"))
      . assert(_ == true)

      test(m"a list of functions which capture is written as a tuple of them"):
        demilitarize:
          class Stage extends scala.caps.SharedCapability { def enter(): Int = 1 }

          def cues(stage: Stage): List[() ->{stage} Int] =
            (() => stage.enter(), () => stage.enter())
      . assert(_ == Nil)

      test(m"where no element type is expected, it is the elements' own"):
        def reversed[element](lines: List[element]): List[element] =
          List.from(lines.stdlib.reverse)

        val ages: List[Int] = reversed((80, 48, 29))
        ages
      . assert(_ == List(29, 48, 80))
