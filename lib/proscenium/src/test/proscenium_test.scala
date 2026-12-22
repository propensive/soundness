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
package proscenium

import soundness.*

// Instances with hashes made bad on purpose, to drive a table kept by an instance hard.
// They can be written here, and nowhere outside this package.

// Every hash is one of four, so most keys are probed for past many others.
object Colliding extends Discernible.Derived[Int]:
  def digest(value: Int): Long = (value & 3).toLong
  def hash(value: Int): Long = (value & 3).toLong
  def hash(value: Int, seed: Long): Long = (value & 3).toLong ^ seed
  def equal(left: Int, right: Int): Boolean = left == right
  def residual(left: Int, right: Int): Boolean = left == right

// Hashes which differ only in their top bits.
object Deep extends Discernible.Derived[Int]:
  def digest(value: Int): Long = value.toLong << 50
  def hash(value: Int): Long = value.toLong << 50
  def hash(value: Int, seed: Long): Long = (value.toLong << 50) ^ seed
  def equal(left: Int, right: Int): Boolean = left == right
  def residual(left: Int, right: Int): Boolean = left == right

object KeyedMapProbe:
  def empty[value](discernible: Int is Discernible): MapTable[Int, value] =
    val registry: Registry[Int, value]^ = new Registry[Int, value](Hashtable.policy(discernible))
    registry.result()

  // A long, fixed sequence of writes and removals applied both to a table kept by an instance,
  // each of which copies it, and to a standard-library map, which must agree after every one:
  // in size, in what each key reads, and, every so often, in everything they hold.
  def agrees(discernible: Int is Discernible, keys: Int, steps: Int): Boolean =
    var keyed: MapTable[Int, Int] = empty[Int](discernible)
    var model = scala.collection.immutable.Map[Int, Int]()
    var state = 0x2545F4914F6CDD1DL
    var step = 0
    var sound = true

    // Bounded by the steps.
    while sound && step < steps do
      state = state*6364136223846793005L + 1442695040888963407L
      val key = ((state >>> 33) % keys).toInt
      val write = ((state >>> 20) & 3L) != 0L

      if write then
        keyed = keyed.updated(key, step)
        model = model.updated(key, step)
      else
        keyed = keyed.removed(key)
        model = model.removed(key)

      sound = keyed.size == model.size && keyed.get(key) == model.get(key)
        && keyed.contains(key) == model.contains(key)

      if sound && step % 64 == 0 then
        sound = keyed.iterator.toMap == model
          && (0 until keys).forall { key => keyed.get(key) == model.get(key) }

      step += 1

    // Emptied again, one key at a time.
    (0 until keys).foreach { key => keyed = keyed.removed(key) }
    sound && keyed.isEmpty && keyed.iterator.isEmpty

object Tests extends Suite("prelude", m"Proscenium Tests"):
  def run(): Unit =
    // Everything the opaque types hide from their users is transparent inside this package, so
    // the consumer's view is exercised from a subpackage instead.
    prosceniumtest.Tests()

    // Laziness probes for the opaque `Chain` (Phase 8 acceptance guards): the cons keeps
    // its tail unforced, pattern-matching forces only the head, and `take`/`continually` never
    // force beyond the demanded prefix (an eager implementation would throw or diverge here).
    test(m"Chain cons does not force its tail"):
      var forced = 0
      def rest: Chain[Int] = { forced += 1; Chain() }
      val stream = 1 #:: rest
      forced

    . assert(_ == 0)

    test(m"Chain pattern match forces only the head"):
      var forced = 0
      def rest: Chain[Int] = { forced += 1; Chain() }
      val stream = 42 #:: rest
      val head = stream match { case head #:: _ => head }
      (head, forced)

    . assert(_ == (42, 0))

    test(m"take on an infinite stream does not diverge"):
      Chain.continually(7).keep(3).to[List]

    . assert(_ == List(7, 7, 7))

    test(m"#::: keeps its lazy suffix unforced"):
      var forced = 0
      def suffix: Chain[Int] = { forced += 1; Chain(9) }
      val stream = Chain(1, 2) #::: suffix
      forced

    . assert(_ == 0)

    suite(m"Array construction"):
      // Frozen arrays compare through `readable`: `==` on an array is reference identity.
      test(m"a literal array holds its elements"):
        Array(1, 2, 3).to[List]
      . assert(_ == List(1, 2, 3))

      test(m"an empty array has no elements"):
        Array.empty[Int].length
      . assert(_ == 0)

      test(m"an allocated array is zero-filled"):
        Array.freeze(Array.allocate[Int](3)).to[List]
      . assert(_ == List(0, 0, 0))

      test(m"an allocated array has the requested length"):
        Array.allocate[Int](5).length
      . assert(_ == 5)

      test(m"fill repeats its element"):
        Array.fill(4)(7).to[List]
      . assert(_ == List(7, 7, 7, 7))

      test(m"fill evaluates its element for each position"):
        var count = 0
        Array.fill(4)({ count += 1; count }).to[List]
      . assert(_ == List(1, 2, 3, 4))

      test(m"tabulate applies its lambda to each index"):
        Array.tabulate(4)(_*10).to[List]
      . assert(_ == List(0, 10, 20, 30))

      test(m"range is end-exclusive"):
        Array.range(2, 6).to[List]
      . assert(_ == List(2, 3, 4, 5))

      test(m"an empty range gives an empty array"):
        Array.range(3, 3).length
      . assert(_ == 0)

      test(m"from copies an iterable"):
        Array.from(scala.List(9, 8, 7)).to[List]
      . assert(_ == List(9, 8, 7))

    suite(m"Array access"):
      test(m"a frozen array reads through readUnchecked"):
        Array(4, 5, 6).readUnchecked(1)
      . assert(_ == 5)

      // Read back through `freeze`, which consumes the exclusive reference: reading the same
      // array through the shared `readUnchecked` while an exclusive reference is still live is
      // a separation failure, which is exactly the discipline the type is there to enforce.
      test(m"an exclusive array reads back what was written"):
        val buffer = Array.allocate[Int](3)
        buffer(0) = 11
        Array.freeze(buffer).readUnchecked(0)
      . assert(_ == 11)

      test(m"an exclusive array is updated in place"):
        val buffer = Array.allocate[Int](3)
        buffer(1) = 42
        Array.freeze(buffer).to[List]
      . assert(_ == List(0, 42, 0))

      test(m"fill overwrites every position"):
        val buffer = Array.allocate[Int](3)
        buffer.fill(8)
        Array.freeze(buffer).to[List]
      . assert(_ == List(8, 8, 8))

      test(m"an array destructures by pattern"):
        Array(1, 2, 3) match
          case Array(a, b, c) => (a, b, c)
          case _              => (0, 0, 0)

      . assert(_ == (1, 2, 3))

      test(m"a pattern of the wrong arity does not match"):
        Array(1, 2, 3) match
          case Array(a, b) => -1
          case _           => 0

      . assert(_ == 0)

    suite(m"Array words"):
      def byte(index: Int): Byte = (index*37 + 11).toByte

      // The word at `index`, assembled a byte at a time, lowest byte first.
      def assembled(index: Int): Long =
        (0 until 8).foldRight(0L)((offset, word) => (word << 8) | (byte(index + offset) & 0xffL))

      test(m"a word is read with its lowest byte first"):
        Array[Byte](1, 2, 3, 4, 5, 6, 7, 8).readWordUnchecked(0)
      . assert(_ == 0x0807060504030201L)

      test(m"a word is read at every offset"):
        val bytes = Array.tabulate[Byte](24)(byte)
        (0 to 16).to(List).filter(index => bytes.readWordUnchecked(index) != assembled(index))
      . assert(_ == Nil)

      test(m"a word is written with its lowest byte first"):
        val buffer = Array.allocate[Byte](10)
        buffer.writeWord(1, 0x0807060504030201L)
        Array.same(Array.freeze(buffer), Array[Byte](0, 1, 2, 3, 4, 5, 6, 7, 8, 0))
      . assert(_ == true)

      test(m"a word written at every offset reads back"):
        (0 to 16).to(List).filter: index =>
          val buffer = Array.allocate[Byte](24)
          buffer.writeWord(index, assembled(index))
          Array.freeze(buffer).readWordUnchecked(index) != assembled(index)

      . assert(_ == Nil)

      test(m"a word reaching past the end is not written at all"):
        val buffer = Array.allocate[Byte](12)

        val raised =
          try
            buffer.writeWord(5, -1L)
            false
          catch case _: IndexOutOfBoundsException => true

        (raised, Array.same(Array.freeze(buffer), Array.allocate[Byte](12)))

      . assert(_ == (true, true))

    suite(m"Array transformation"):
      test(m"mapping a frozen array gives a frozen array"):
        Array(1, 2, 3).map(_*2).to[List]
      . assert(_ == List(2, 4, 6))

      test(m"mapping may change the element type"):
        Array(1, 2, 3).map(String.valueOf(_).nn).to[List]
      . assert(_ == List("1", "2", "3"))

      test(m"place transfers a window"):
        val buffer = Array.allocate[Int](4)
        buffer.place(Array(1, 2, 3, 4), 1, 0, 2)
        Array.freeze(buffer).to[List]
      . assert(_ == List(2, 3, 0, 0))

      test(m"growing preserves the existing content"):
        val buffer = Array.allocate[Int](2)
        buffer(0) = 5
        buffer(1) = 6
        Array.freeze(Array.grow(buffer, 4)).to[List]
      . assert(_ == List(5, 6, 0, 0))

      test(m"growing to a shorter size truncates"):
        val buffer = Array.allocate[Int](4)
        buffer.fill(3)
        Array.freeze(Array.grow(buffer, 2)).to[List]
      . assert(_ == List(3, 3))

      test(m"freezing preserves the content"):
        val buffer = Array.allocate[Int](2)
        buffer(0) = 1
        buffer(1) = 2
        Array.freeze(buffer).to[List]
      . assert(_ == List(1, 2))

    suite(m"Ledger"):
      // A `Ledger` is exactly a `Map` that promises insertion order; that promise is the
      // whole reason the type exists, and it is what these tests check.
      test(m"a ledger iterates in insertion order"):
        Ledger(t"c" -> 3, t"a" -> 1, t"b" -> 2).keys.to[List]
      . assert(_ == List(t"c", t"a", t"b"))

      test(m"insertion order survives many entries, where a Map's would not"):
        val pairs = (0 until 32).map { n => (n, n*n) }
        Ledger.from(pairs).keys.to[List]
      . assert(_ == List.from(0 until 32))

      test(m"an empty ledger has no entries"):
        Ledger.empty[Text, Int].size
      . assert(_ == 0)

      test(m"a ledger looks up by key"):
        Ledger(t"a" -> 1, t"b" -> 2).at(t"b")
      . assert(_ == 2)

      test(m"a later pair for the same key wins"):
        Ledger(t"a" -> 1, t"a" -> 2).at(t"a")
      . assert(_ == 2)

      test(m"a collection converts to a ledger"):
        scala.List((1, t"one"), (2, t"two")).to(Ledger).keys.to[List]
      . assert(_ == List(1, 2))

    suite(m"Set, Map and Sequence"):
      test(m"a set discards duplicates"):
        Set(1, 2, 2, 3).size
      . assert(_ == 3)

      test(m"an empty set has no elements"):
        Set.empty[Int].size
      . assert(_ == 0)

      test(m"a set is built from an iterable"):
        Set.from(scala.List(1, 1, 2))
      . assert(_ == Set(1, 2))

      test(m"a map looks up by key"):
        Map(t"a" -> 1, t"b" -> 2)(t"a")
      . assert(_ == 1)

      test(m"an empty map has no entries"):
        Map.empty[Text, Int].size
      . assert(_ == 0)

      test(m"a sequence keeps its order"):
        Sequence(3, 1, 2)
      . assert(_ == Sequence(3, 1, 2))

      test(m"a sequence destructures by pattern"):
        Sequence(1, 2) match
          case Sequence(a, b) => (a, b)
          case _              => (0, 0)

      . assert(_ == (1, 2))

      test(m"an empty sequence has no elements"):
        Sequence.empty[Int].size
      . assert(_ == 0)


    suite(m"Comparison"):
      test(m"a negative sign is a Less comparison"):
        Comparison(-42)
      . assert(_ == Comparison.Less)

      test(m"a positive sign is a More comparison"):
        Comparison(42)
      . assert(_ == Comparison.More)

      test(m"a zero sign is a Same comparison"):
        Comparison(0)
      . assert(_ == Comparison.Same)

      test(m"a Less comparison answers only to less"):
        (Comparison.Less.less, Comparison.Less.same, Comparison.Less.more)
      . assert(_ == (true, false, false))

      test(m"a Same comparison answers only to same"):
        (Comparison.Same.less, Comparison.Same.same, Comparison.Same.more)
      . assert(_ == (false, true, false))

      test(m"a More comparison answers only to more"):
        (Comparison.More.less, Comparison.More.same, Comparison.More.more)
      . assert(_ == (false, false, true))

      test(m"flipping exchanges Less and More"):
        (Comparison.Less.flip, Comparison.Same.flip, Comparison.More.flip)
      . assert(_ == (Comparison.More, Comparison.Same, Comparison.Less))

      test(m"the signs of the three comparisons"):
        (Comparison.Less.sign, Comparison.Same.sign, Comparison.More.sign)
      . assert(_ == (-1, 0, 1))

      test(m"a decisive comparison ignores what follows it"):
        Comparison.More.also(Comparison.Less)
      . assert(_ == Comparison.More)

      test(m"a Same comparison defers to what follows it"):
        Comparison.Same.also(Comparison.Less)
      . assert(_ == Comparison.Less)

      test(m"the second comparison of a decisive chain is never evaluated"):
        var evaluated = false
        Comparison.Less.also { evaluated = true; Comparison.More }
        evaluated
      . assert(_ == false)

    suite(m"Perfect hashing"):
      // Whether a program sends each key to a slot of its own, below its capacity.
      def perfect(hash: PerfectHash, keys: scala.Array[Long], width: Int): Boolean =
        val slots = scala.collection.immutable.List.tabulate(keys.length/width): index =>
          hash.slot(keys, index*width)

        slots.distinct.length == slots.length && slots.forall { slot => slot >= 0 && slot < hash.capacity }

      def found(keys: scala.Array[Long], width: Int): PerfectHash =
        PerfectHash.search(keys, width).nn

      test(m"a single key has a table of one slot"):
        val hash = found(scala.Array(42L), 1)
        (hash.capacity, hash.slot(scala.Array(42L), 0))
      . assert(_ == (1, 0))

      test(m"consecutive integers are separated by a window of their bits"):
        val keys = scala.Array.tabulate(16)(_.toLong)
        val hash = found(keys, 1)
        (perfect(hash, keys, 1), hash.capacity, hash.cost)
      . assert(_ == (true, 16, 2))

      test(m"keys differing only in their high bits are separated"):
        val keys = scala.Array.tabulate(8) { index => index.toLong << 56 }
        val hash = found(keys, 1)
        (perfect(hash, keys, 1), hash.capacity)
      . assert(_ == (true, 8))

      test(m"five scattered keys fit a table of no more than eight slots"):
        val keys = PerfectHashProbe.keys(1L, 5)
        val hash = found(keys, 1)
        (perfect(hash, keys, 1), hash.capacity <= 8)
      . assert(_ == (true, true))

      test(m"a thousand scattered keys are separated"):
        val keys = PerfectHashProbe.keys(2L, 1000)
        val hash = found(keys, 1)
        (perfect(hash, keys, 1), hash.capacity <= 1024)
      . assert(_ == (true, true))

      test(m"a displaced program fills exactly as many slots as keys"):
        val keys = PerfectHashProbe.keys(3L, 1000)
        val hash = found(keys, 1)
        (perfect(hash, keys, 1), hash.capacity, hash.table.length)
      . assert(_ == (true, 1000, 512))

      test(m"ten thousand scattered keys are separated"):
        val keys = PerfectHashProbe.keys(4L, 10000)
        val hash = found(keys, 1)
        (perfect(hash, keys, 1), hash.capacity)
      . assert(_ == (true, 10000))

      test(m"keys of two words are separated"):
        val keys = PerfectHashProbe.keys(5L, 60)
        val hash = found(keys, 2)
        (perfect(hash, keys, 2), hash.capacity <= 32)
      . assert(_ == (true, true))

      test(m"keys of two words differing only in the second are separated"):
        val keys = scala.Array.tabulate(40) { index => if index%2 == 0 then 7L else index.toLong*977 }
        val hash = found(keys, 2)
        perfect(hash, keys, 2)
      . assert(_ == true)

      test(m"the same keys always give the same program"):
        val keys = PerfectHashProbe.keys(8L, 300)
        val first = found(keys, 1)
        val second = found(keys, 1)
        first.steps == second.steps && first.capacity == second.capacity
      . assert(_ == true)

      test(m"two equal keys cannot be separated"):
        PerfectHash.search(scala.Array(3L, 9L, 3L), 1, 64) == null
      . assert(_ == true)

      test(m"a spliced window agrees with the program run on every key"):
        val keys = PerfectHashProbe.keys(9L, 4)
        val hash = found(keys, 1)
        scala.collection.immutable.List.range(0, 4).forall: index =>
          PerfectHashProbe.spliced(9L, 4)(keys(index)) == hash.slot(keys, index)
      . assert(_ == true)

      test(m"a spliced displacement agrees with the program run on every key"):
        val keys = PerfectHashProbe.keys(10L, 200)
        val hash = found(keys, 1)
        scala.collection.immutable.List.range(0, 200).forall: index =>
          PerfectHashProbe.spliced(10L, 200)(keys(index)) == hash.slot(keys, index)
      . assert(_ == true)

      test(m"a spliced program agrees with the program run on words that are not keys"):
        val hash = found(PerfectHashProbe.keys(10L, 200), 1)
        val others = PerfectHashProbe.keys(11L, 200)
        scala.collection.immutable.List.range(0, 200).forall: index =>
          PerfectHashProbe.spliced(10L, 200)(others(index)) == hash.slot(others, index)
      . assert(_ == true)

      test(m"a dispatch over names with empty slots finds each name and no other"):
        val found = PerfectHashProbe.names.map(SwitchProbe.named(_))
        (found, SwitchProbe.named("Pericle"), SwitchProbe.named(""))
      . assert(_ == (scala.collection.immutable.List.range(0, 9), -1, -1))

    suite(m"Switching"):
      import SwitchProbe.*

      val plays = scala.collection.immutable.List
        ( "Hamlet", "Macbeth", "Othello", "Cymbeline", "Pericles", "Coriolanus", "Aa", "BB", "",
          "Lear", "hamlet", "Timon" )

      test(m"a switch on a text agrees with the match"):
        plays.forall { name => play(name) == playMatched(name) }
      . assert(_ == true)

      test(m"texts which share a hash code reach their own cases"):
        (play("Aa"), play("BB"))
      . assert(_ == (7, 8))

      test(m"a switch on a pair agrees with the match"):
        plays.forall: name =>
          scala.collection.immutable.List('i', 'v', 'x').forall: act =>
            pair((name, act)) == pairMatched((name, act))
      . assert(_ == true)

      test(m"a position bound in some case is left out of the hash"):
        plays.forall: name =>
          scala.collection.immutable.List.range(0, 6).forall: act =>
            outcome(scene(Scene(name, act))) == outcome(sceneMatched(Scene(name, act)))
      . assert(_ == true)

      test(m"a switch on a case class of four fields agrees with the match"):
        plays.forall: name =>
          scala.collection.immutable.List.range(0, 6).forall: act =>
            scala.collection.immutable.List.range(0, 3).forall: scene =>
              line(Line(name, act, scene, true)) == lineMatched(Line(name, act, scene, true)) &&
                line(Line(name, act, scene, false)) == lineMatched(Line(name, act, scene, false))
      . assert(_ == true)

      test(m"a switch on nested case classes agrees with the match"):
        plays.forall: name =>
          scala.collection.immutable.List.range(0, 4).forall: act =>
            Genre.values.forall: genre =>
              val subject = Cue(Line(name, act, 1, true), genre)
              cue(subject) == cueMatched(subject)
      . assert(_ == true)

      test(m"a switch with no last case fails as a match does"):
        outcome(scene(Scene("Timon", 1)))
      . assert(_ == None)

      test(m"a switch on an enumeration and a flag agrees with the match"):
        Genre.values.forall: value =>
          outcome(genre(value, false)) == outcome(genreMatched(value, false)) &&
            outcome(genre(value, true)) == outcome(genreMatched(value, true))
      . assert(_ == true)

      test(m"alternatives reach the one case from each of their slots"):
        scala.collection.immutable.List(1L, 10L, 100L, 1000L, -1L, 1000000000000L, 7L, 0L, 8L)
        . forall { value => outcome(number(value)) == outcome(numberMatched(value)) }
      . assert(_ == true)

      test(m"the subject of a switch is evaluated once"):
        evaluations()
      . assert(_ == 1)

    suite(m"A sequence beside the standard library's vector"):
      test(m"a sequence agrees at every size where its tree changes shape"):
        SequenceProbe.boundaries
      . assert(_ == true)

      test(m"a sequence of references agrees through a long run of operations"):
        SequenceProbe.agrees(0x9E3779B97F4A7C15L, 6000, false)(using Sequence.Shape.boxed[Any])
      . assert(_ == true)

      test(m"a sequence of two kinds of element agrees through a long run"):
        SequenceProbe.agrees(0x3C6EF372FE94F82AL, 6000, true)(using Sequence.Shape.boxed[Any])
      . assert(_ == true)

      test(m"an unboxed sequence agrees through a long run of operations"):
        SequenceProbe.agrees(0xDAA66D2C7DDF743FL, 6000, false)
          ( using Universal.cast[Sequence.Shape[Any]](Sequence.Shape.ints) )
      . assert(_ == true)

      test(m"an unboxed sequence given other elements agrees through a long run"):
        SequenceProbe.agrees(0x78DDE6E5FD29F054L, 6000, true)
          ( using Universal.cast[Sequence.Shape[Any]](Sequence.Shape.ints) )
      . assert(_ == true)

      test(m"sequences made from one another by adding at their ends stay apart"):
        SequenceProbe.branches(0x243F6A8885A308D3L, 20000, false)(using Sequence.Shape.boxed[Any])
      . assert(_ == true)

      test(m"unboxed sequences made from one another stay apart"):
        SequenceProbe.branches(0x13198A2E03707344L, 20000, true)
          ( using Universal.cast[Sequence.Shape[Any]](Sequence.Shape.ints) )
      . assert(_ == true)

      test(m"short sequences made from one another at either end stay apart"):
        SequenceProbe.brief(0xA4093822299F31D0L, 20000, true)(using Sequence.Shape.boxed[Any])
      . assert(_ == true)

      test(m"short unboxed sequences made from one another stay apart"):
        SequenceProbe.brief(0x082EFA98EC4E6C89L, 20000, false)
          ( using Universal.cast[Sequence.Shape[Any]](Sequence.Shape.ints) )
      . assert(_ == true)

    suite(m"Frozen tables kept by an instance"):
      test(m"a table edited by copying agrees with the standard library's"):
        KeyedMapProbe.agrees(Discernible.int, 512, 4000)
      . assert(_ == true)

      test(m"a table edited by copying agrees when most hashes collide"):
        KeyedMapProbe.agrees(Colliding, 96, 4000)
      . assert(_ == true)

      test(m"a table edited by copying agrees when hashes share high bits"):
        KeyedMapProbe.agrees(Deep, 512, 4000)
      . assert(_ == true)

      test(m"removing a key which is not there copies nothing"):
        val value = "Illyria"
        val map = KeyedMapProbe.empty[String](Colliding).updated(1, value).updated(5, value)
        (Universal.eq(map.removed(9), map), Universal.eq(map.removed(13), map), map.size)
      . assert(_ == (true, true, 2))

      test(m"an update leaves the table it was made from as it was"):
        val first =
          (0 until 200).foldLeft(KeyedMapProbe.empty[Int](Deep)) { (map, key) => map.updated(key, 0) }

        val second = first.updated(7, 1)
        (first.size, first.get(7), second.get(7), second.size)
      . assert(_ == (200, scala.Some(0), scala.Some(1), 200))

      test(m"every entry of an edited table is visited once"):
        val map =
          (0 until 300).foldLeft(KeyedMapProbe.empty[Int](Colliding)): (map, key) =>
            map.updated(key, 1)

        var total = 0
        map.foreachEntry { (key, value) => total += key*value }
        (total, map.iterator.map(_(0)).sum)
      . assert(_ == (44850, 44850))
