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

package murmuration

import soundness.*
import proscenium.dysasymptotics.linearSize // the suite reads list sizes; the cost is irrelevant here
import proscenium.dysasymptotics.linearEdit // single edits are what these suites build their fixtures with

import murmuration.subsumes

// By name, so that `Map` is Proscenium's and not the stdlib's: through `soundness.*` a stdlib
// `Map` matches `Mappable.Fallback.iterable`, whose operand is the `(key, value)` pair, and
// `map` would silently map entries instead of values.
import proscenium.{List, Set, Map, Sequence, Ledger}

// A type whose order is expressed only as a stdlib `Ordering`, for checking that the bridge in
// `Comparable`'s companion still makes it sortable.
case class Suit(rank: Int) derives Discernible

// A collection whose `Countable` lies about how many elements it has, so that the size `sort`
// takes from it is exercised as the hint it is rather than the promise it looks like.
case class Miscounted(elements: List[Int], claim: Int)

// Keys kept by an exact `Discernible`: an enumeration by its ordinal, a record by its one field.
enum Play derives Discernible:
  case Lear, Hamlet, Macbeth, Othello, Tempest, Cymbeline, Pericles

case class Verse(number: Int) derives Discernible

// An element which only its derived instance finds again, when its weight is not a number.
case class Burden(pounds: Double) derives Discernible

// Keys kept by a derived instance of more than one word, which a perfect map reads by digest.
case class Speech(speaker: Text, line: Int) derives Discernible

object Miscounted:
  given traversable: Miscounted is Traversable by Int =
    elements => Iterator.from(List.iterator(elements.elements))

  given reshapable: Miscounted is Reshapable.Stable by Int to List[Int] =
    elements => List.build[Int]: list => elements.each(list.add(_))

  given countable: Miscounted is Countable:
    def size(self: Miscounted): Int = self.claim

// Deterministic pseudo-random values, so every run of the suite sorts exactly the same input.
// `modulus` fixes how many distinct keys there are, and so how many ties the sort must break.
def pseudorandom(count: Int, modulus: Int): List[Int] =
  val builder = scala.collection.immutable.Vector.newBuilder[Int]
  var state = 12345L
  var index = 0

  while index < count do
    state = state*6364136223846793005L + 1442695040888963407L
    builder += ((state >>> 33)%modulus).toInt
    index += 1

  List.from(builder.result())

object Tests extends Suite("collections", m"Murmuration tests"):
  def run(): Unit =
    suite(m"has"):
      test(m"a list contains its element"):
        List(1, 2, 3).has(2)
      . assert(_ == true)

      test(m"a list does not contain an absent element"):
        List(1, 2, 3).has(4)
      . assert(_ == false)

      test(m"a set contains its element"):
        Set(t"a", t"b").has(t"a")
      . assert(_ == true)

      test(m"a sequence contains its element"):
        Sequence(1, 2).has(1)
      . assert(_ == true)

      test(m"text contains its character"):
        t"hello".has('e')
      . assert(_ == true)

      test(m"text does not contain an absent character"):
        t"hello".has('z')
      . assert(_ == false)

    suite(m"map"):
      test(m"a list maps elementwise"):
        List(1, 2, 3).map(_*2)
      . assert(_ == List(2, 4, 6))

      test(m"a set maps elementwise"):
        Set(1, 2, 3).map(_*2)
      . assert(_ == Set(2, 4, 6))

      test(m"mapping may change the element type"):
        List(1, 2).map(Universal.toString(_).tt)
      . assert(_ == List(t"1", t"2"))

      // A `Map` is `Mappable` over its *values*: mapping preserves the keys, which is the whole
      // reason `map` is driven by `Mappable` rather than by `Traversable` plus `Reshapable`.
      test(m"a map maps its values, keeping its keys"):
        Map(t"a" -> 1, t"b" -> 2).map(_*10)
      . assert(_ == Map(t"a" -> 10, t"b" -> 20))

    suite(m"remap"):
      // `remap` is the pairwise counterpart: it sees a `Map`'s entries as tuples.
      test(m"a map remaps its entries as pairs"):
        Map(t"a" -> 1).remap { (key, value) => (key, value + 1) }
      . assert(_ == Map(t"a" -> 2))

      test(m"a list remaps like map"):
        List(1, 2).remap(_ + 1)
      . assert(_ == List(2, 3))

    suite(m"subsumes"):
      test(m"a contiguous run is subsumed"):
        List(1, 2, 3, 4).subsumes(List(2, 3))
      . assert(_ == true)

      test(m"a non-contiguous selection is not subsumed"):
        List(1, 2, 3, 4).subsumes(List(2, 4))
      . assert(_ == false)

      // The receiver is bound unbranded: `subsumes` takes `self`, so a literal-constructed
      // receiver carries `& Populated` into the parameter type and cannot be asked about an
      // empty argument at all.
      test(m"the empty subsequence is always subsumed"):
        val pair: List[Int] = List(1, 2)
        pair.subsumes(List.empty[Int])
      . assert(_ == true)

      test(m"a longer subsequence is not subsumed"):
        List(1, 2).subsumes(List(1, 2, 3))
      . assert(_ == false)

      test(m"a run at the start is subsumed"):
        List(1, 2, 3).subsumes(List(1, 2))
      . assert(_ == true)

      test(m"a run at the end is subsumed"):
        List(1, 2, 3).subsumes(List(2, 3))
      . assert(_ == true)

      // Text takes an overload that goes through `String.indexOf`, skipping the traversal
      // entirely; it must agree with the generic definition.
      test(m"text subsumes a substring"):
        t"hello world".subsumes(t"lo wo")
      . assert(_ == true)

      test(m"text does not subsume a non-substring"):
        t"hello world".subsumes(t"lowo")
      . assert(_ == false)

      test(m"text subsumes the empty text"):
        t"hello".subsumes(t"")
      . assert(_ == true)

    suite(m"starts and ends on bytes"):
      val data = Data(1, 2, 3, 4)

      test(m"data starts with an empty prefix"):
        data.starts(Data())
      . assert(_ == true)

      test(m"data starts with itself"):
        data.starts(Data(1, 2, 3, 4))
      . assert(_ == true)

      test(m"data starts with a shorter prefix"):
        data.starts(Data(1, 2))
      . assert(_ == true)

      test(m"data does not start with a longer prefix"):
        data.starts(Data(1, 2, 3, 4, 5))
      . assert(_ == false)

      test(m"data does not start with a prefix whose last byte differs"):
        data.starts(Data(1, 2, 4))
      . assert(_ == false)

      test(m"empty data starts with an empty prefix only"):
        (Data().starts(Data()), Data().starts(Data(1)))
      . assert(_ == (true, false))

      test(m"data ends with an empty suffix"):
        data.ends(Data())
      . assert(_ == true)

      test(m"data ends with itself"):
        data.ends(Data(1, 2, 3, 4))
      . assert(_ == true)

      test(m"data ends with a shorter suffix"):
        data.ends(Data(3, 4))
      . assert(_ == true)

      test(m"data does not end with a longer suffix"):
        data.ends(Data(0, 1, 2, 3, 4))
      . assert(_ == false)

      test(m"data does not end with a suffix whose first byte differs"):
        data.ends(Data(1, 3, 4))
      . assert(_ == false)

      test(m"a prefix is not a suffix"):
        (data.ends(Data(1, 2)), data.starts(Data(3, 4)))
      . assert(_ == (false, false))

    suite(m"starts and ends on lists and sequences"):
      val list = List(1, 2, 3, 4)
      val sequence = Sequence(1, 2, 3, 4)

      test(m"a list starts with its prefix and with nothing"):
        (list.starts(List(1, 2)), list.starts(List[Int]()), list.starts(list))
      . assert(_ == (true, true, true))

      test(m"a list does not start with a longer or differing list"):
        (list.starts(List(1, 2, 3, 4, 5)), list.starts(List(1, 3)))
      . assert(_ == (false, false))

      test(m"a list ends with its suffix and with nothing"):
        (list.ends(List(3, 4)), list.ends(List[Int]()), list.ends(list))
      . assert(_ == (true, true, true))

      test(m"a list does not end with a longer or differing list"):
        (list.ends(List(0, 1, 2, 3, 4)), list.ends(List(2, 4)), list.ends(List(1, 2)))
      . assert(_ == (false, false, false))

      test(m"a sequence starts with its prefix"):
        (sequence.starts(Sequence(1, 2)), sequence.starts(Sequence(2)))
      . assert(_ == (true, false))

      test(m"a sequence ends with its suffix"):
        (sequence.ends(Sequence(3, 4)), sequence.ends(Sequence(3)))
      . assert(_ == (true, false))

    suite(m"bind and flatMap"):
      test(m"binding flattens the results"):
        List(1, 2).bind { n => List(n, n*10) }
      . assert(_ == List(1, 10, 2, 20))

      test(m"flatMap is the same operation under the desugaring name"):
        List(1, 2).flatMap { n => List(n, n*10) }
      . assert(_ == List(1, 10, 2, 20))

      test(m"binding may cross shapes"):
        List(1, 2).bind { n => Set(n) }
      . assert(_ == List(1, 2))

      test(m"a for-comprehension desugars through flatMap and withFilter"):
        for
          a <- List(1, 2, 3)
          if a > 1
          b <- List(a*10)
        yield b

      . assert(_ == List(20, 30))

    suite(m"filter, exists, count and fold"):
      test(m"filtering keeps the matching elements"):
        List(1, 2, 3, 4).filter(_%2 == 0)
      . assert(_ == List(2, 4))

      test(m"exists finds a matching element"):
        List(1, 2, 3).exists(_ == 2)
      . assert(_ == true)

      test(m"exists reports no matching element"):
        List(1, 2, 3).exists(_ == 9)
      . assert(_ == false)

      test(m"count counts the matching elements"):
        List(1, 2, 3, 4).count(_%2 == 0)
      . assert(_ == 2)

      test(m"fold accumulates from the initial state"):
        List(1, 2, 3).fold(0)(_ + _)
      . assert(_ == 6)

      test(m"fold on an empty collection is the initial state"):
        List.empty[Int].fold(7)(_ + _)
      . assert(_ == 7)

      test(m"foreach visits every element"):
        var total = 0
        List(1, 2, 3).foreach { n => total += n }
        total
      . assert(_ == 6)

    suite(m"flat"):
      test(m"nesting is flattened one level"):
        List(List(1, 2), List(3)).flat
      . assert(_ == List(1, 2, 3))

      test(m"the inner shape may differ from the outer"):
        List(Set(1), Set(2)).flat
      . assert(_ == List(1, 2))

    suite(m"trace, excerpt and zip"):
      test(m"trace records every intermediate state, initial first"):
        List(1, 2, 3).trace(0)(_ + _)
      . assert(_ == List(0, 1, 3, 6))

      test(m"excerpt takes a run by position, end-exclusive"):
        List(1, 2, 3, 4, 5).excerpt(1, 3)
      . assert(_ == List(2, 3))

      test(m"excerpt is total when the bounds fall outside"):
        List(1, 2).excerpt(5, 9)
      . assert(_ == List())

      test(m"excerpt clamps a partially-outside range"):
        List(1, 2, 3).excerpt(2, 99)
      . assert(_ == List(3))

      test(m"zip pairs elements positionally"):
        List(1, 2, 3).zip(List(t"a", t"b", t"c"))
      . assert(_ == List((1, t"a"), (2, t"b"), (3, t"c")))

      test(m"zip stops at the shorter side"):
        List(1, 2, 3).zip(List(t"a"))
      . assert(_ == List((1, t"a")))

    suite(m"group, sort and distinct"):
      test(m"grouping keys the source's own shape"):
        List(1, 2, 3, 4).group(_%2)
      . assert(_ == Map(1 -> List(1, 3), 0 -> List(2, 4)))

      test(m"sorting by a key orders the elements"):
        import sortingAlgorithms.timsort
        List(3, 1, 2).order(-_)
      . assert(_ == List(3, 2, 1))

      test(m"sorting without a key uses the elements' own order"):
        import sortingAlgorithms.timsort
        List(3, 1, 2).sort
      . assert(_ == List(1, 2, 3))

      test(m"distinct drops repeats, keeping the first"):
        List(1, 2, 1, 3, 2).distinct
      . assert(_ == List(1, 2, 3))

      test(m"deduplicate keeps the first element for each key"):
        List(10, 43, 22, 71, 52).deduplicate(_%10)
      . assert(_ == List(10, 43, 22, 71))

      // Like `distinct`, which occurrence survives is positional, so unordered shapes
      // cannot deduplicate.
      test(m"a set cannot be deduplicated"):
        demilitarize:
          Set(1, 2, 3).deduplicate(_%2)
      . assert(!_.nil)

      // `sort` demands `Reshapable.Stable`, so an unordered shape cannot be sorted: the
      // alternative would be to sort and then silently drop the order again.
      test(m"a set cannot be sorted"):
        demilitarize:
          import sortingAlgorithms.timsort
          Set(3, 1, 2).sort
      . assert(!_.nil)

      test(m"a set cannot be excerpted"):
        demilitarize:
          Set(3, 1, 2).excerpt(0, 1)
      . assert(!_.nil)

      // `sweep` is deliberately not `Stable`: gathering from a set is meaningful.
      test(m"a set can be swept"):
        Set(1, 2, 3, 4).sweep { case n if n%2 == 0 => n*10 }
      . assert(_ == Set(20, 40))

    suite(m"span, sweep and batched"):
      test(m"span splits at the first failure"):
        List(1, 2, 3, 1).span(_ < 3)
      . assert(_ == (List(1, 2), List(3, 1)))

      test(m"span with no match gives an empty prefix"):
        List(3, 1).span(_ < 3)
      . assert(_ == (List(), List(3, 1)))

      test(m"span with a total match gives an empty remainder"):
        List(1, 2).span(_ < 3)
      . assert(_ == (List(1, 2), List()))

      test(m"sweep filters and maps in one pass"):
        List(1, 2, 3, 4).sweep { case n if n%2 == 0 => n*10 }
      . assert(_ == List(20, 40))

      test(m"partition splits by the predicate, keeping order on both sides"):
        List(1, 2, 3, 4, 5).partition(_%2 == 0)
      . assert(_ == (List(2, 4), List(1, 3, 5)))

      // Unlike `span`, `partition` ignores position, so it is not `Stable`-gated.
      test(m"a set can be partitioned"):
        Set(1, 2, 3, 4).partition(_%2 == 0)
      . assert(_ == (Set(2, 4), Set(1, 3)))

      test(m"batched splits into runs of at most the given size"):
        List(1, 2, 3, 4, 5).batched(2)
      . assert(_ == List(List(1, 2), List(3, 4), List(5)))

      test(m"a batch size larger than the source gives one batch"):
        List(1, 2).batched(9)
      . assert(_ == List(List(1, 2)))

    suite(m"Reshaping across shapes"):
      // The `Fallback`/`Fallback2` priority ladder decides what a `Map` or `Ledger` reshapes
      // into when the lambda's result is not itself a pair. Ambiguity here is the classic
      // failure mode, so each rung is pinned.
      test(m"a map whose entries map to pairs stays a map"):
        Map(1 -> t"a").remap { (key, value) => (key + 1, value) }
      . assert(_ == Map(2 -> t"a"))

      test(m"a map whose entries map to non-pairs becomes a list"):
        Map(1 -> t"a").remap { (key, value) => key }
      . assert(_ == List(1))

      test(m"a ledger whose entries map to non-pairs becomes a list"):
        Ledger(1 -> t"a", 2 -> t"b").remap { (key, value) => key }
      . assert(_ == List(1, 2))

      test(m"a ledger keeps insertion order when reshaped to a list"):
        Ledger(2 -> t"b", 1 -> t"a").remap { (key, value) => key }
      . assert(_ == List(2, 1))

      test(m"text reshapes to text"):
        t"hello".filter(_ != 'l')
      . assert(_ == t"heo")

      test(m"text traverses as characters"):
        t"abc".fold(0)((total, _) => total + 1)
      . assert(_ == 3)

    suite(m"Iterator"):
      test(m"each visits every element in order"):
        val seen = scala.collection.mutable.ListBuffer[Int]()
        Iterator(1, 2, 3).each(seen += _)
        seen.toList
      . assert(_ == scala.List(1, 2, 3))

      test(m"fold, exists, all, count and size drain the iterator"):
        ( Iterator(1, 2, 3, 4).fold(0)(_ + _),
          Iterator(1, 2, 3, 4).exists(_ == 3),
          Iterator(1, 2, 3, 4).all(_ < 5),
          Iterator(1, 2, 3, 4).count(_%2 == 0),
          Iterator(1, 2, 3, 4).size )
      . assert(_ == (10, true, true, 2, 4))

      test(m"map, filter and sweep are lazy and compose"):
        Iterator(1, 2, 3, 4, 5).map(_*10).filter(_ > 10).sweep { case n if n != 40 => n/10 }.to[List]
      . assert(_ == List(2, 3, 5))

      test(m"keep and skip by count and by predicate"):
        val counted = Iterator.range(0, 10).skip(2).keep(5).to[List]
        val tested = Iterator.range(0, 10).skip(_ < 2).keep(_ < 7).to[List]
        (counted, tested)
      . assert(_ == (List(2, 3, 4, 5, 6), List(2, 3, 4, 5, 6)))

      test(m"zip, indexed, trace, excerpt, batched and distinct"):
        ( Iterator(1, 2, 3).zip(Iterator(4, 5)).to[List],
          Iterator(7, 8).indexed.to[List],
          Iterator(1, 2, 3).trace(0)(_ + _).to[List],
          Iterator.range(0, 10).excerpt(3, 6).to[List],
          Iterator.range(0, 5).batched(2).to[List],
          Iterator(1, 1, 2, 3, 2).distinct.to[List] )
      . assert(_ == (List((1, 4), (2, 5)), List((7, 0), (8, 1)), List(0, 1, 3, 6), List(3, 4, 5),
          List(List(0, 1), List(2, 3), List(4)), List(1, 2, 3)))

      test(m"concat and flatMap over collections"):
        ( Iterator(1, 2).concat(Iterator(3)).to[List],
          Iterator(1, 2, 3).flatMap(n => List.fill(n)(n)).to[List] )
      . assert(_ == (List(1, 2, 3), List(1, 2, 2, 3, 3, 3)))

      test(m"a stepped range counts down"):
        Iterator.range(10, 0, -3).to[List]
      . assert(_ == List(10, 7, 4, 1))

      test(m"a pull loop reads every element exactly once"):
        def recur(consume pull: Iterator.Pull[Int], total: Int): Int = pull match
          case Iterator.Exhausted             => total
          case cursor: Iterator.Cursor[Int] =>
            val value = cursor.value
            recur(cursor.pull, total + value)

        recur(Iterator(1, 2, 3, 4).pull, 0)
      . assert(_ == 10)

      test(m"next yields the sentinel once exhausted, and keeps yielding it"):
        val iterator = Iterator(1)
        (iterator.next(), iterator.next(), iterator.next())
      . assert(_ == (1, Iterator.Exhausted, Iterator.Exhausted))

      test(m"seek stops at the first match and leaves the rest"):
        val iterator = Iterator(1, 2, 3, 4)
        val found = iterator.seek(_ > 1)(-1)(identity(_))
        (found, iterator.to[List])
      . assert(_ == (2, List(3, 4)))

      test(m"chain is lazy and memoizes"):
        var pulled = 0
        val iterator = Iterator.range(0, 100).map { n => pulled += 1; n }
        // [test-harness] the chain retains the iterator, which is exclusive: read here as if it did not
        val chain: Chain[Int] = scala.caps.unsafe.unsafeAssumePure(iterator.chain)
        val first = chain.head

        (first, pulled <= 1)
      . assert(_ == (0, true))

      test(m"to reshapes into a Set"):
        Iterator(3, 1, 3, 2).to[Set]
      . assert(_ == Set(1, 2, 3))

      test(m"a cursor cannot be pulled twice"):
        demilitarize:
          Iterator(1, 2).pull match
            case Iterator.Exhausted           => 0
            case cursor: Iterator.Cursor[Int] =>
              cursor.pull
              cursor.pull
              1
        . nil
      . assert(_ == false)

      test(m"an iterator cannot be used after a combinator consumed it"):
        demilitarize:
          val iterator = Iterator(1, 2)
          val mapped = iterator.map(_ + 1)
          iterator.size + mapped.size
        . nil
      . assert(_ == false)

      // A lazy chain records what it has yet to run, so it cannot carry the tactic of a
      // `safely` block out of the block (#2678).
      test(m"a chain cannot carry a tactic out of its block"):
        demilitarize:
          val escaped: Chain[Int] = safely(Chain(t"1", t"x").map(_.as[Int])).or(Chain())
        . nil
      . assert(_ == false)

      test(m"a chain evaluated within its block leaves it"):
        safely:
          val numbers = Chain(t"1", t"2").map(_.as[Int])
          numbers.strict
        . or(Chain()).to[List]
      . assert(_ == List(1, 2))

      test(m"a chain which retains a tactic converts to a list within its block"):
        safely(Chain(t"1", t"2").map(_.as[Int]).to[List]).or(Nil)
      . assert(_ == List(1, 2))

      test(m"a chain made with a pure function retains nothing"):
        val doubled: Chain[Int] = Chain(1, 2, 3).map(_*2)
        doubled.to[List]
      . assert(_ == List(2, 4, 6))


    suite(m"Sorting algorithms"):
      // Deliberately no import at this level: the algorithm is chosen per test, and a
      // file-level import would leak into the `demilitarize` blocks below.
      val shuffled = List(5, 3, 9, 1, 7, 3, 8, 2, 6, 0, 4)
      val ascending = List(0, 1, 2, 3, 3, 4, 5, 6, 7, 8, 9)

      test(m"sorting needs an algorithm to be chosen"):
        demilitarize:
          List(3, 1, 2).sort
      . assert(!_.nil)

      test(m"two algorithms in scope are ambiguous"):
        demilitarize:
          import sortingAlgorithms.{timsort, quicksort}
          List(3, 1, 2).sort
      . assert(!_.nil)

      test(m"Timsort orders a list"):
        import sortingAlgorithms.timsort
        shuffled.sort
      . assert(_ == ascending)

      test(m"Powersort orders a list"):
        import sortingAlgorithms.powersort
        shuffled.sort
      . assert(_ == ascending)

      test(m"Quicksort orders a list"):
        import sortingAlgorithms.quicksort
        shuffled.sort
      . assert(_ == ascending)

      test(m"Heapsort orders a list"):
        import sortingAlgorithms.heapsort
        shuffled.sort
      . assert(_ == ascending)

      test(m"bubble sort orders a list"):
        import sortingAlgorithms.bubbleSort
        shuffled.sort
      . assert(_ == ascending)

      test(m"insertion sort orders a list"):
        import sortingAlgorithms.insertionSort
        shuffled.sort
      . assert(_ == ascending)

      // Long enough that Powersort's merge policy runs, and Quicksort recurses past its
      // insertion-sort cutoff, rather than every input being sorted by the small-case path.
      val long = List.from((0 until 500).map { n => (n*37)%500 })
      val longAscending = List.from(0 until 500)

      test(m"Powersort orders five hundred elements"):
        import sortingAlgorithms.powersort
        long.sort
      . assert(_ == longAscending)

      test(m"Quicksort orders five hundred elements"):
        import sortingAlgorithms.quicksort
        long.sort
      . assert(_ == longAscending)

      test(m"Heapsort orders five hundred elements"):
        import sortingAlgorithms.heapsort
        long.sort
      . assert(_ == longAscending)

      // Sorted, reverse-sorted and constant input are the cases the adaptive algorithms
      // shortcut, and the ones a mis-set loop bound corrupts.
      test(m"already-sorted input is left alone"):
        import sortingAlgorithms.powersort
        ascending.sort
      . assert(_ == ascending)

      test(m"reversed input is reordered"):
        import sortingAlgorithms.powersort
        ascending.reverse.sort
      . assert(_ == ascending)

      test(m"every element the same"):
        import sortingAlgorithms.quicksort
        List(7, 7, 7, 7, 7).sort
      . assert(_ == List(7, 7, 7, 7, 7))

      test(m"an empty list sorts to itself"):
        import sortingAlgorithms.heapsort
        List[Int]().sort
      . assert(_ == List[Int]())

      test(m"a single element sorts to itself"):
        import sortingAlgorithms.bubbleSort
        List(1).sort
      . assert(_ == List(1))

      test(m"a sequence sorts to a sequence"):
        import sortingAlgorithms.insertionSort
        Sequence(3, 1, 2).sort
      . assert(_ == Sequence(1, 2, 3))

      test(m"text sorts to text"):
        import sortingAlgorithms.quicksort
        t"soundness".sort
      . assert(_ == t"dennosssu")

      test(m"sorting by a projection under each algorithm"):
        import sortingAlgorithms.heapsort
        List(t"ccc", t"a", t"bb").order(_.s.length)
      . assert(_ == List(t"a", t"bb", t"ccc"))

      // The stable algorithms must leave equal-keyed elements in their source order; the pairs
      // share a key, so only their relative order can tell the difference.
      val pairs = List((1, t"a"), (0, t"b"), (1, t"c"), (0, t"d"), (1, t"e"))
      val stably = List((0, t"b"), (0, t"d"), (1, t"a"), (1, t"c"), (1, t"e"))

      test(m"Timsort is stable"):
        import sortingAlgorithms.timsort
        pairs.order(_(0))
      . assert(_ == stably)

      test(m"Powersort is stable"):
        import sortingAlgorithms.powersort
        pairs.order(_(0))
      . assert(_ == stably)

      test(m"insertion sort is stable"):
        import sortingAlgorithms.insertionSort
        pairs.order(_(0))
      . assert(_ == stably)

      test(m"bubble sort is stable"):
        import sortingAlgorithms.bubbleSort
        pairs.order(_(0))
      . assert(_ == stably)

      // Every receiver shape sorts through the same algorithm, so they agree exactly.
      test(m"every shape sorts the same way"):
        import sortingAlgorithms.quicksort
        val list = List(3, 1, 2).sort
        val sequence = Sequence(3, 1, 2).sort
        (list, sequence)
      . assert(_ == (List(1, 2, 3), Sequence(1, 2, 3)))

      // A type whose order is still expressed as a stdlib `Ordering` sorts through the bridge
      // in `Comparable`'s companion.
      test(m"a type with only an Ordering can be sorted"):
        import sortingAlgorithms.timsort
        given ordering: scala.math.Ordering[Suit] = scala.math.Ordering.by(_.rank)
        List(Suit(3), Suit(1), Suit(2)).sort
      . assert(_ == List(Suit(1), Suit(2), Suit(3)))

    // Galloping engages only after one run has won seven comparisons in a row, which none of
    // the inputs above is large or lopsided enough to reach. These are, and each is checked
    // against Timsort — the JDK's own, which is stable — element for element: every element
    // carries its source position, so a merge that got its tie-breaking backwards would put
    // some equal pair in the other order and the two results would differ.
    suite(m"Powersort merging"):
      def agreesWithTimsort(data: List[Int]): Boolean =
        val tagged: List[(Int, Int)] = data.indexed.map { (element, ordinal) => (element, ordinal.n0) }

        val byPowersort =
          import sortingAlgorithms.powersort
          tagged.order(_(0))

        val byTimsort =
          import sortingAlgorithms.timsort
          tagged.order(_(0))

        byPowersort == byTimsort

      test(m"five thousand values, fifty distinct keys"):
        agreesWithTimsort(pseudorandom(5000, 50))
      . assert(_ == true)

      test(m"five thousand values, all keys distinct"):
        agreesWithTimsort(pseudorandom(5000, 1000000))
      . assert(_ == true)

      test(m"five thousand values, two distinct keys"):
        agreesWithTimsort(pseudorandom(5000, 2))
      . assert(_ == true)

      // Two ascending runs of the same values: every comparison in the merge is a tie, which
      // is the case a merge that gallops in the wrong direction gets wrong.
      test(m"two identical ascending runs"):
        agreesWithTimsort(List.from((0 until 2500) ++ (0 until 2500)))
      . assert(_ == true)

      // A long ascending run, one element that belongs before all of it, then another long
      // ascending run: the merge takes the single element and then the whole of the left run
      // in one gallop.
      test(m"a merge won almost entirely by one run"):
        agreesWithTimsort(List.from((1000 until 3000) ++ scala.Seq(0) ++ (3000 until 5000)))
      . assert(_ == true)

      // The same, with the lopsidedness the other way about.
      test(m"a merge won almost entirely by the other run"):
        agreesWithTimsort(List.from((3000 until 5000) ++ scala.Seq(9999) ++ (1000 until 3000)))
      . assert(_ == true)

      test(m"eight ascending runs of ties"):
        agreesWithTimsort(List.from((0 until 4000).map { n => (n%500)/10 }))
      . assert(_ == true)

      test(m"descending, which each run reverses"):
        agreesWithTimsort(List.from((0 until 3000).reverse))
      . assert(_ == true)

      test(m"already ascending, which needs no merge at all"):
        agreesWithTimsort(List.from(0 until 3000))
      . assert(_ == true)

      test(m"ascending with every hundredth element displaced"):
        agreesWithTimsort:
          List.from((0 until 3000).map { n => if n%100 == 0 then (n + 1500)%3000 else n })
      . assert(_ == true)

    // The one shape that deserves a specialization: an array's elements are already in the
    // arrangement the algorithms work on, so `sort()` rearranges them where they lie. Arrays
    // are frozen unless explicitly allocated, so each test starts from a fresh exclusive copy.
    suite(m"Sorting an array in place"):
      def mutableCopy[element: ClassTag](values: List[element]): Array[element]^ =
        val array = Array.allocate[element](values.size)
        val iterator = values.stdlib.iterator
        var index = 0

        while iterator.hasNext do
          array(index) = iterator.next()
          index += 1

        array

      def sortedInPlace[element: {ClassTag, Comparable}](values: List[element])
        ( using SortAlgorithm )
      :   List[element] =

        val array = mutableCopy(values)
        array.sort()
        Array.freeze(array).to[List]

      test(m"a reference array sorts in place"):
        import sortingAlgorithms.quicksort
        import soundness.collationComparable
        import collations.codepointCollation
        sortedInPlace(List(t"c", t"a", t"b"))
      . assert(_ == List(t"a", t"b", t"c"))

      // A primitive array is not a reference array, so its elements take a different route —
      // the JDK's sort of that primitive, where they lie — and must come out in the same order.
      test(m"a primitive array sorts in place"):
        import sortingAlgorithms.powersort
        sortedInPlace(List(5, 3, 9, 1, 7, 3, 8, 2, 6, 0, 4))
      . assert(_ == List(0, 1, 2, 3, 3, 4, 5, 6, 7, 8, 9))

      test(m"a Long array sorts in place"):
        import sortingAlgorithms.timsort
        sortedInPlace(List(5L, -3L, 9000000000L, 1L, -9000000000L, 0L))
      . assert(_ == List(-9000000000L, -3L, 0L, 1L, 5L, 9000000000L))

      test(m"a Short array sorts in place"):
        import sortingAlgorithms.timsort
        sortedInPlace(List(5, -3, 300, 1, -300, 0).map(_.toShort))
      . assert(_ == List(-300, -3, 0, 1, 5, 300).map(_.toShort))

      test(m"a Byte array sorts in place as signed bytes"):
        import sortingAlgorithms.timsort
        sortedInPlace(List(5, -3, 127, 1, -128, 0).map(_.toByte))
      . assert(_ == List(-128, -3, 0, 1, 5, 127).map(_.toByte))

      test(m"a Char array sorts in place"):
        import sortingAlgorithms.timsort
        sortedInPlace(List('m', 'a', 'c', 'b', 'e', 't', 'h'))
      . assert(_ == List('a', 'b', 'c', 'e', 'h', 'm', 't'))

      test(m"a Float array sorts in place"):
        import sortingAlgorithms.timsort
        sortedInPlace(List(2.5f, -1.0f, 0.25f, 16.0f))
      . assert(_ == List(-1.0f, 0.25f, 2.5f, 16.0f))

      // The standard order of a `Double` is total: negative zero comes before zero, and a NaN
      // after everything. They are read as bits, since neither is told apart by `==`.
      test(m"a Double array sorts in place in the total order"):
        import sortingAlgorithms.timsort
        val infinity = Double.PositiveInfinity
        val nan = Double.NaN
        val sorted = sortedInPlace(List(0.0, nan, -0.0, infinity, -1.5, -infinity, 2.0))
        val expected = List(-infinity, -1.5, -0.0, 0.0, 2.0, infinity, nan)
        sorted.map(java.lang.Double.doubleToLongBits(_))
        == expected.map(java.lang.Double.doubleToLongBits(_))
      . assert(_ == true)

      // The primitive sort is of the standard order alone, so an array in another order must
      // still be sorted by the algorithm, in the order it was given.
      test(m"a primitive array in another order sorts in that order"):
        import sortingAlgorithms.powersort
        given descending: Int is Comparable =
          (left, right) => Comparison(java.lang.Integer.compare(right, left))

        sortedInPlace(List(5, 3, 9, 1, 7, 3, 8, 2, 6, 0, 4))
      . assert(_ == List(9, 8, 7, 6, 5, 4, 3, 3, 2, 1, 0))

      test(m"sorting a large primitive array in place agrees with sorting a list"):
        import sortingAlgorithms.quicksort
        val values = pseudorandom(20000, 5000)
        sortedInPlace(values) == values.sort
      . assert(_ == true)

      test(m"an empty array sorts to itself"):
        import sortingAlgorithms.heapsort
        val array = Array.allocate[Int](0)
        array.sort()
        Array.freeze(array).to[List]
      . assert(_ == List[Int]())

      test(m"a single-element array sorts to itself"):
        import sortingAlgorithms.bubbleSort
        sortedInPlace(List(7))
      . assert(_ == List(7))

      test(m"sorting in place agrees with sorting a list"):
        import sortingAlgorithms.timsort
        val values = pseudorandom(2000, 500)
        val array = mutableCopy(values)
        array.sort()
        Array.freeze(array).to[List] == values.sort
      . assert(_ == true)

      test(m"every algorithm sorts an array in place alike"):
        val values = pseudorandom(1000, 100)

        def inPlace(algorithm: SortAlgorithm): List[Int] =
          given SortAlgorithm = algorithm
          val array = mutableCopy(values)
          array.sort()
          Array.freeze(array).to[List]

        val results =
          scala.collection.immutable.List
           ( inPlace(sortingAlgorithms.timsort),
             inPlace(sortingAlgorithms.powersort),
             inPlace(sortingAlgorithms.quicksort),
             inPlace(sortingAlgorithms.heapsort),
             inPlace(sortingAlgorithms.insertionSort),
             inPlace(sortingAlgorithms.bubbleSort) )

        results.distinct.length
      . assert(_ == 1)

      // The two `sort`s are told apart by the receiver and the parens: a collection answers
      // with a new collection, an exclusive array rearranges itself and answers with nothing.
      test(m"the two sorts are distinguished by their receivers"):
        import sortingAlgorithms.timsort
        val array = mutableCopy(List(3, 1, 2))
        val sorted: List[Int] = List(3, 1, 2).sort
        val inPlace: Unit = array.sort()
        (sorted, Array.freeze(array).to[List])
      . assert(_ == (List(1, 2, 3), List(1, 2, 3)))

      // `sort` on an array means the in-place one, whatever the parens: an extension is chosen
      // by its receiver before its argument list is considered. A frozen array has no writer to
      // sort through, so it is rejected rather than silently sorted into a copy.
      test(m"a frozen array cannot be sorted in place"):
        demilitarize:
          import sortingAlgorithms.timsort
          Array(3, 1, 2).sort()
      . assert(!_.nil)

      test(m"a frozen array does not take the collection sort either"):
        demilitarize:
          import sortingAlgorithms.timsort
          Array(3, 1, 2).sort
      . assert(!_.nil)

      // `order` is not overloaded, so it still sorts a frozen array into a new one — which is
      // what to reach for when the array must not be written to.
      test(m"a frozen array orders into a new array"):
        import sortingAlgorithms.timsort
        val array: Array[Int]^{} = Array(3, 1, 2).order(identity)
        array.to[List]
      . assert(_ == List(1, 2, 3))

      test(m"sorting in place needs an algorithm to be chosen"):
        demilitarize:
          val array = Array.allocate[Int](3)
          array.sort()
      . assert(!_.nil)

    // Sizing the scratch array from `Countable` is an optimization, and one that must not be
    // able to lose or invent elements when the count is wrong.
    suite(m"Sorting with a known size"):
      test(m"a countable receiver sorts correctly"):
        import sortingAlgorithms.timsort
        Miscounted(List(3, 1, 2), 3).sort
      . assert(_ == List(1, 2, 3))

      test(m"an under-reported count loses nothing"):
        import sortingAlgorithms.timsort
        Miscounted(List(5, 3, 9, 1, 7), 2).sort
      . assert(_ == List(1, 3, 5, 7, 9))

      test(m"an over-reported count invents nothing"):
        import sortingAlgorithms.timsort
        Miscounted(List(5, 3, 9, 1, 7), 50).sort
      . assert(_ == List(1, 3, 5, 7, 9))

      test(m"a count of zero loses nothing"):
        import sortingAlgorithms.timsort
        Miscounted(List(2, 1), 0).sort
      . assert(_ == List(1, 2))

      test(m"an empty countable receiver sorts to nothing"):
        import sortingAlgorithms.timsort
        Miscounted(List(), 0).sort
      . assert(_ == List[Int]())

      // A `List`'s `Countable` is gated behind `linearSize`, since counting one is a traversal;
      // without that import the sort takes its elements from an iterator of unknown length, and
      // must of course still sort them.
      test(m"sorting a list works either side of the linearSize gate"):
        import sortingAlgorithms.timsort
        val counted =
          import dysasymptotics.linearSize
          List(3, 1, 2).sort

        (counted, List(3, 1, 2).sort)
      . assert(_ == (List(1, 2, 3), List(1, 2, 3)))

    // `order` sorts keys interleaved with their elements, through algorithms compiled a second
    // time to move both cells together — and, for Timsort, through an implementation of our own,
    // since `java.util.Arrays.sort` cannot move pairs. The standard library's `sortBy` is the
    // outside oracle here: it is stable, and it is nobody's code but the standard library's.
    suite(m"Ordering by an interleaved key"):
      def keyed(count: Int, modulus: Int): List[(Int, Int)] =
        pseudorandom(count, modulus).indexed.map { (element, ordinal) => (element, ordinal.n0) }

      // Sorting pairs by their first component, with `zipWithIndex` making every element
      // distinct: a stable sort must leave equal keys in their original order.
      def agreesWithStdlib(data: List[(Int, Int)]): Boolean =
        val expected = List.from(data.stdlib.sortBy(_(0)))

        val byTimsort =
          import sortingAlgorithms.timsort
          data.order(_(0))

        val byPowersort =
          import sortingAlgorithms.powersort
          data.order(_(0))

        val byInsertion =
          import sortingAlgorithms.insertionSort
          data.order(_(0))

        val byBubble =
          import sortingAlgorithms.bubbleSort
          data.order(_(0))

        byTimsort == expected && byPowersort == expected && byInsertion == expected
        && byBubble == expected

      test(m"five thousand elements, fifty distinct keys"):
        agreesWithStdlib(keyed(5000, 50))
      . assert(_ == true)

      test(m"five thousand elements, every key distinct"):
        agreesWithStdlib(keyed(5000, 1000000))
      . assert(_ == true)

      test(m"five thousand elements, two distinct keys"):
        agreesWithStdlib(keyed(5000, 2))
      . assert(_ == true)

      test(m"a hundred elements, so that no run is extended"):
        agreesWithStdlib(keyed(100, 10))
      . assert(_ == true)

      test(m"already ordered by the key"):
        agreesWithStdlib(List.from((0 until 3000).map { n => (n, n) }))
      . assert(_ == true)

      test(m"ordered against the key"):
        agreesWithStdlib(List.from((0 until 3000).map { n => (3000 - n, n) }))
      . assert(_ == true)

      test(m"one element, and none"):
        agreesWithStdlib(List((1, 0))) && agreesWithStdlib(List())
      . assert(_ == true)

      // The unstable algorithms cannot be held to the order of equal keys, only to the keys.
      test(m"the unstable algorithms order the keys alike"):
        val data = keyed(5000, 50)
        val expected = List.from(data.stdlib.sortBy(_(0)).map(_(0)))

        val byQuicksort =
          import sortingAlgorithms.quicksort
          data.order(_(0)).map(_(0))

        val byHeapsort =
          import sortingAlgorithms.heapsort
          data.order(_(0)).map(_(0))

        byQuicksort == expected && byHeapsort == expected
      . assert(_ == true)

    suite(m"Maps optimized by a perfect hash"):
      val court: Map[Text, Int] =
        Map
          ( t"Lear" -> 80, t"Cordelia" -> 25, t"Goneril" -> 40, t"Regan" -> 38, t"Kent" -> 48,
            t"Gloucester" -> 60, t"Edgar" -> 28, t"Edmund" -> 27, t"Albany" -> 42,
            t"Cornwall" -> 44, t"Oswald" -> 33 )

      val optimized: Map[Text, Int] = court.optimize

      // Whether a map is read through a perfect hash: the one thing here that only its
      // runtime class can say.
      def perfect[key, value](map: Map[key, value]): Boolean =
        scala.Universal.cast[Matchable](map).isInstanceOf[proscenium.PerfectMap[?, ?]]

      test(m"an optimized map of texts is read through a perfect hash"):
        perfect(optimized)
      . assert(_ == true)

      test(m"an optimized map finds every key it was made with"):
        court.all { entry => optimized.at(entry(0)) == entry(1) }
      . assert(_ == true)

      test(m"an optimized map does not find a key it was not made with"):
        (optimized.at(t"Fool"), optimized.at(t""), optimized.defines(t"France"))
      . assert(_ == (Unset, Unset, false))

      test(m"an optimized map equals the map it was made from"):
        optimized == court && court == optimized && Universal.hashCode(optimized) == Universal.hashCode(court)
      . assert(_ == true)

      test(m"an optimized map has every entry of the map it was made from"):
        optimized.all { entry => court.at(entry(0)) == entry(1) }
      . assert(_ == true)

      test(m"defining a key on an optimized map gives a map with them all"):
        val more = optimized.define(t"Fool", 30)
        (more == court.define(t"Fool", 30), more.at(t"Fool"), optimized.at(t"Fool"))
      . assert(_ == (true, 30, Unset))

      test(m"omitting a key from an optimized map leaves the rest"):
        val fewer = optimized.omit(t"Lear")
        (fewer == court.omit(t"Lear"), fewer.at(t"Lear"), fewer.at(t"Kent"))
      . assert(_ == (true, Unset, 48))

      test(m"a map of integers is optimized"):
        val squares: Map[Int, Int] = Map.build[Int, Int]: map =>
          var number = 0

          while number < 300 do
            map(number*7919 + 13) = number*number
            number += 1

        val fast = squares.optimize

        ( perfect(fast),
          squares.all { entry => fast.at(entry(0)) == entry(1) },
          fast.at(14),
          fast == squares )
      . assert(_ == (true, true, Unset, true))

      test(m"a long key of an optimized map is found"):
        val ages: Map[Long, Int] =
          Map[Long, Int](1L -> 10, 2L -> 20, 3L -> 30, 4L -> 40, 5L -> 50, 6L -> 60).optimize

        (perfect(ages), ages.at(3L), ages.at(7L))
      . assert(_ == (true, 30, Unset))

      test(m"an optimized map of texts is read by their digests"):
        scala.Universal.cast[Matchable](optimized).isInstanceOf[proscenium.PerfectMap.Digested[?, ?]]
      . assert(_ == true)

      test(m"an optimized map of integers is read by their words"):
        val ranks = Map(1 -> t"one", 2 -> t"two", 3 -> t"three", 4 -> t"four", 5 -> t"five").optimize
        (scala.Universal.cast[Matchable](ranks).isInstanceOf[proscenium.PerfectMap.Worded[?, ?]], ranks.at(2))
      . assert(_ == (true, t"two"))

      // "Aa" and "BB" have the same hash code, as do "AaAa", "AaBB", "BBAa" and "BBBB".
      test(m"texts with the same hash code are optimized by a seeded hash"):
        val same =
          Map(t"Aa" -> 1, t"BB" -> 2, t"AaAa" -> 3, t"AaBB" -> 4, t"BBAa" -> 5, t"BBBB" -> 6)

        val fast = same.optimize

        ( perfect(fast),
          scala.Universal.cast[proscenium.PerfectMap.Digested[Text, Int]](fast).seed != 0L,
          same.all { entry => fast.at(entry(0)) == entry(1) },
          fast.at(t"AaAb"),
          fast == same )
      . assert(_ == (true, true, true, Unset, true))

      test(m"a map of records of more than one word is optimized by their digests"):
        val speeches: Map[Speech, Int] = Map.build[Speech, Int]: map =>
          var line = 0

          while line < 200 do
            map(Speech(if line%2 == 0 then t"Lear" else t"Fool", line)) = line*3
            line += 1

        val fast = speeches.optimize

        ( scala.Universal.cast[Matchable](fast).isInstanceOf[proscenium.PerfectMap.Digested[?, ?]],
          speeches.all { entry => fast.at(entry(0)) == entry(1) },
          fast.at(Speech(t"Lear", 1)),
          fast == speeches )
      . assert(_ == (true, true, Unset, true))

      test(m"a map of four entries is left as it was"):
        perfect(Map(t"Lear" -> 80, t"Kent" -> 48, t"Edgar" -> 28, t"Oswald" -> 33).optimize)
      . assert(_ == false)

      test(m"a map whose keys are of no hashable kind is left as it was"):
        val pairs: Map[(Int, Int), Int] =
          Map((1, 1) -> 1, (1, 2) -> 2, (2, 1) -> 3, (2, 2) -> 4, (3, 1) -> 5, (3, 2) -> 6)

        val same = pairs.optimize
        (perfect(same), same == pairs)
      . assert(_ == (false, true))

    suite(m"Maps optimized by a perfect hash of their keys' words"):
      def discerned[key, value](map: Map[key, value]): Boolean =
        scala.Universal.cast[Matchable](map).isInstanceOf[proscenium.PerfectMap.Worded[?, ?]]

      // Every play but the first and the last, so that the key whose word is zero is absent.
      val acts: Map[Play, Int] = Map.build[Play, Int]: map =>
        map(Play.Hamlet) = 5
        map(Play.Macbeth) = 6
        map(Play.Othello) = 7
        map(Play.Tempest) = 8
        map(Play.Cymbeline) = 9

      val quick: Map[Play, Int] = acts.optimize

      val verses: Map[Verse, Int] = Map.build[Verse, Int]: map =>
        var number = 1

        while number <= 300 do
          map(Verse(number*7919 + 13)) = number*number
          number += 1

      test(m"an optimized map of enumeration keys is read by their words"):
        discerned(quick)
      . assert(_ == true)

      test(m"an optimized map of enumeration keys finds every key"):
        acts.all { entry => quick.at(entry(0)) == entry(1) }
      . assert(_ == true)

      test(m"an optimized map of enumeration keys finds no absent key"):
        (quick.at(Play.Lear), quick.at(Play.Pericles), quick.defines(Play.Lear))
      . assert(_ == (Unset, Unset, false))

      def dense[key, value](map: Map[key, value]): Boolean =
        scala.Universal.cast[Matchable](map).isInstanceOf[proscenium.PerfectMap.Dense[?, ?]]

      test(m"enumeration keys of consecutive ordinals need no hash"):
        dense(quick)
      . assert(_ == true)

      test(m"integer keys which fill a range are read by their distance"):
        val ranks = Map(3 -> t"three", 4 -> t"four", 5 -> t"five", 6 -> t"six", 7 -> t"seven")
        val fast = ranks.optimize

        ( dense(fast),
          ranks.all { entry => fast.at(entry(0)) == entry(1) },
          fast.at(2),
          fast.at(8),
          fast.at(-3),
          fast.defines(Int.MaxValue) )
      . assert(_ == (true, true, Unset, Unset, Unset, false))

      test(m"integer keys with a gap are hashed, not read by distance"):
        val ranks = Map(3 -> t"three", 4 -> t"four", 5 -> t"five", 6 -> t"six", 9 -> t"nine")
        val fast = ranks.optimize
        (discerned(fast), dense(fast), fast.at(9), fast.at(7))
      . assert(_ == (true, false, t"nine", Unset))

      test(m"a fixed map of consecutive integers is read by their distance"):
        val scenes = Map.fixed(1 -> t"Elsinore", 2 -> t"a room", 3 -> t"Polonius's house",
            4 -> t"the platform", 5 -> t"the ramparts")

        (dense(scenes), scenes.at(1), scenes.at(5), scenes.at(0), scenes.at(6), scenes.size)
      . assert(_ == (true, t"Elsinore", t"the ramparts", Unset, Unset, 5))

      test(m"a fixed map of consecutive integers is traversed in full"):
        val scenes = Map.fixed(1 -> 10, 2 -> 20, 3 -> 30, 4 -> 40, 5 -> 50)
        scenes == Map(1 -> 10, 2 -> 20, 3 -> 30, 4 -> 40, 5 -> 50)
      . assert(_ == true)

      test(m"an optimized map of enumeration keys equals its source"):
        quick == acts && acts == quick && quick.size == 5
      . assert(_ == true)

      test(m"defining a key on a map optimized by words gives them all"):
        val more = quick.define(Play.Lear, 4)
        (more == acts.define(Play.Lear, 4), more.at(Play.Lear), quick.at(Play.Lear))
      . assert(_ == (true, 4, Unset))

      test(m"omitting a key from a map optimized by words leaves the rest"):
        val fewer = quick.omit(Play.Hamlet)
        (fewer == acts.omit(Play.Hamlet), fewer.at(Play.Hamlet), fewer.at(Play.Tempest))
      . assert(_ == (true, Unset, 8))

      test(m"a map of three hundred one-field records is optimized"):
        val fast = verses.optimize

        ( discerned(fast),
          verses.all { entry => fast.at(entry(0)) == entry(1) },
          fast.at(Verse(0)),
          fast.at(Verse(14)),
          fast == verses )
      . assert(_ == (true, true, Unset, Unset, true))

      test(m"a map of four enumeration keys is left as it was"):
        discerned(acts.omit(Play.Hamlet).optimize)
      . assert(_ == false)

    suite(m"Shapes rebuilt by the instance of their elements"):
      val nan = Burden(Double.NaN)

      val burdens: Set[Burden] = Set.build[Burden]: set =>
        set.add(nan)
        set.add(Burden(1.0))
        set.add(Burden(2.0))

      val loads: Map[Burden, Int] = Map.build[Burden, Int]: map =>
        map(nan) = 1
        map(Burden(1.0)) = 2

      test(m"a filtered set of derived elements is rebuilt by their instance"):
        val kept = burdens.filter(_ != Burden(1.0))
        (kept.has(nan), kept.has(Burden(1.0)), (kept :+ nan) == kept)
      . assert(_ == (true, false, true))

      test(m"a set remapped to derived elements is built by their instance"):
        val made = Set(1.0, 2.0, Double.NaN).remap(Burden(_))
        (made.has(nan), made.has(Burden(2.0)), made.has(Burden(3.0)))
      . assert(_ == (true, true, false))

      test(m"a list converted to a set of derived elements finds them again"):
        val made = List(nan, Burden(1.0), nan).to[Set]
        (made.has(nan), made.has(Burden(1.0)), made.has(Burden(2.0)))
      . assert(_ == (true, true, false))

      test(m"a filtered map of derived keys is rebuilt by their instance"):
        val kept = loads.filter(_(1) < 2)
        (kept.at(nan), kept.at(Burden(1.0)))
      . assert(_ == (1, Unset))

      test(m"pairs converted to a map of derived keys find them again"):
        val made = List(nan -> 1, Burden(1.0) -> 2, nan -> 3).to[Map]
        (made.at(nan), made.at(Burden(1.0)), made.at(Burden(2.0)))
      . assert(_ == (3, 2, Unset))

      test(m"a filtered list keeps its order"):
        List(5, 3, 8, 1, 9, 2).filter(_ > 2)
      . assert(_ == List(5, 3, 8, 9))

      test(m"a filtered ledger keeps the order of its keys"):
        Ledger(t"Lear" -> 80, t"Kent" -> 48, t"Edgar" -> 28).filter(_(1) < 60).to[List]
      . assert(_ == List(t"Kent" -> 48, t"Edgar" -> 28))

      test(m"a list of more elements than a buffer holds converts to an array"):
        val array = List.range(0, 100).to[Array]
        (array.length, array.to[List])
      . assert(_ == (100, List.range(0, 100)))

    suite(m"Collections walked by their own tables"):
      val sizes: scala.List[Int] = scala.List(0, 1, 4, 5, 64, 1000)

      // Every operation which visits a whole collection, on one made of `size` keys, beside
      // the same answers reckoned from the keys themselves.
      def walked[key: Discernible](size: Int)(key: Int => key)(weight: key => Int): Boolean =
        val keys = scala.List.tabulate(size)(key)
        val map: Map[key, Int] = Map.from(keys.map { key => key -> weight(key) })
        val set: Set[key] = Set.from(keys)
        val ledger: Ledger[key, Int] = Ledger.from(keys.map { key => key -> weight(key) })
        val total = keys.map(weight).sum
        val even = keys.count { key => weight(key)%2 == 0 }
        var visited = 0
        map.foreach { entry => visited += entry(1) }
        var seen = 0
        set.foreach { key => seen += weight(key) }
        var listed: scala.List[key] = scala.Nil
        ledger.foreach { entry => listed = entry(0) :: listed }

        map.fold(0) { (sum, entry) => sum + entry(1) } == total
        && set.fold(0) { (sum, key) => sum + weight(key) } == total
        && ledger.fold(0) { (sum, entry) => sum + entry(1) } == total
        && visited == total && seen == total && listed.reverse == keys
        && map.count { entry => entry(1)%2 == 0 } == even
        && set.count { key => weight(key)%2 == 0 } == even
        && ledger.count { entry => entry(1)%2 == 0 } == even
        && map.all { entry => entry(1) == weight(entry(0)) }
        && set.all { key => weight(key) >= 0 }
        && ledger.all { entry => entry(1) >= 0 }
        && map.all { entry => entry(1) != size - 1 } == (size == 0)
        && map.exists { entry => entry(1) == size - 1 } == (size > 0)
        && set.exists { key => weight(key) == size - 1 } == (size > 0)
        && ledger.exists { entry => entry(1) == size - 1 } == (size > 0)
        && !map.exists { entry => entry(1) == size }
        && keys.forall { key => map.at(key) == weight(key) && map.defines(key) && set.has(key) }
        && keys.forall { key => ledger.at(key) == weight(key) && ledger.defines(key) }

      test(m"integer keys are folded, counted and found in an unboxed table"):
        sizes.forall { size => walked[Int](size)(identity)(identity) }
      . assert(_ == true)

      test(m"long keys are folded, counted and found in an unboxed table"):
        sizes.forall { size => walked[Long](size)(_.toLong << 33)(key => (key >> 33).toInt) }
      . assert(_ == true)

      test(m"text keys are folded, counted and found in a flat table"):
        sizes.forall { size => walked[Text](size)(key => t"line$key")(_.s.drop(4).toInt) }
      . assert(_ == true)

      test(m"keys kept by their own instance are folded, counted and found"):
        sizes.forall { size => walked[Verse](size)(Verse(_))(_.number) }
      . assert(_ == true)

      test(m"an absent key is not found, whatever the table"):
        val numbers: Map[Int, Int] = Map.from(scala.List.tabulate(64) { key => key -> key })
        val longs: Map[Long, Text] = Map.from(scala.List.tabulate(64) { key => key.toLong -> t"x" })
        val few: Map[Text, Int] = Map(t"Lear" -> 80, t"Kent" -> 48, t"Fool" -> 20)
        val names: Set[Text] = Set(t"Lear", t"Kent", t"Fool", t"Edgar")
        val counts: Set[Int] = Set.from(scala.List.tabulate(64)(identity))

        ( numbers.at(64), numbers.defines(64), numbers.at(0), longs.at(64L), longs.defines(-1L),
          few.at(t"Kant"), few.at(t"Kent"), few.defines(t"Lean"), names.has(t"Edgar"),
          names.has(t"Edgas"), counts.has(64), counts.has(0) )
      . assert(_ == (Unset, false, 0, Unset, false, Unset, 48, false, true, false, false, true))

      test(m"a small ledger of integers finds each key and no other"):
        val ledger: Ledger[Int, Text] = Ledger(3 -> t"three", 1 -> t"one", 2 -> t"two", 0 -> t"zero")
        (ledger.at(0), ledger.at(3), ledger.at(4), ledger.defines(2), ledger.defines(-1))
      . assert(_ == (t"zero", t"three", Unset, true, false))

      test(m"a map converts to a list of its entries, each once"):
        val map: Map[Text, Int] = Map.from(scala.List.tabulate(100) { key => t"line$key" -> key })
        val entries = map.to[List]
        (entries.size, entries.fold(0) { (sum, entry) => sum + entry(1) })
      . assert(_ == (100, 4950))

    suite(m"Shapes rebuilt in the table of their elements"):
      def table(collection: Any): Text = runtimeClass(collection).getSimpleName.nn.tt

      val lines: List[Int] = List.range(1, 41)
      val parts: List[Text] = List(t"Lear", t"Kent", t"Edgar", t"Edmund", t"Regan", t"Goneril")

      test(m"a list of integers converts to an unboxed set"):
        val made = lines.to[Set]
        (table(made), made.size, made.has(17), made.has(41))
      . assert(_ == (t"IntRoster", 40, true, false))

      test(m"pairs of integers convert to an unboxed map"):
        val made = lines.map { line => line -> line*line }.to[Map]
        (table(made), made.size, made.at(7), made.at(41))
      . assert(_ == (t"IntInt", 40, 49, Unset))

      test(m"pairs keyed by integers convert to a map of unboxed keys"):
        val made = parts.map { part => part.length -> part }.to[Map]
        (table(made), made.at(5), made.at(3))
      . assert(_ == (t"IntRef", t"Regan", Unset))

      test(m"a filtered set of integers is rebuilt unboxed"):
        val kept = lines.to[Set].filter(_%2 == 0)
        (table(kept), kept.size, kept.has(18), kept.has(17))
      . assert(_ == (t"IntRoster", 20, true, false))

      test(m"a set of texts remapped to their lengths is built unboxed"):
        val made = parts.to[Set].remap(_.length)
        (table(made), made.size, made.has(7), made.has(3))
      . assert(_ == (t"IntRoster", 4, true, false))

      test(m"a filtered map of integers is rebuilt unboxed"):
        val kept = lines.map { line => line -> line*line }.to[Map].filter(_(1) > 100)
        (table(kept), kept.size, kept.at(11), kept.at(10))
      . assert(_ == (t"IntInt", 30, 121, Unset))

      test(m"elements grouped by an integer are kept under unboxed keys"):
        val grouped = parts.group(_.length)
        (table(grouped), grouped.at(4), grouped.at(6))
      . assert(_ == (t"IntRef", List(t"Lear", t"Kent"), List(t"Edmund")))

      test(m"a sequence of a union's cases converts to a set of the union"):
        def gather(parts: (Int | Text)*): Set[Int | Text] = parts.to[Set]
        val made = gather(1, t"Lear", 2)
        (made.size, made.has(2), made.has(t"Lear"))
      . assert(_ == (3, true, true))

      test(m"a set of texts is still the generic table"):
        table(parts.to[Set]) == t"IntRoster"
      . assert(_ == false)

    suite(m"Sets read through a perfect hash"):
      // Whether a set's elements are the keys of a perfect table, which `Set.keyed` hands back
      // as it is.
      def perfect[element](set: Set[element]): Boolean =
        scala.Universal.cast[Matchable](Set.keyed(set)).isInstanceOf[proscenium.PerfectMap[?, ?]]

      val household: Set[Text] =
        Set(t"Lear", t"Cordelia", t"Goneril", t"Regan", t"Kent", t"Gloucester", t"Edgar", t"Fool")

      test(m"a fixed set of texts is read through a perfect hash"):
        val fixed =
          Set.fixed(t"Lear", t"Cordelia", t"Goneril", t"Regan", t"Kent", t"Gloucester", t"Edgar", t"Fool")

        ( perfect(fixed), fixed.has(t"Kent"), fixed.has(t"Oswald"), fixed.size, fixed == household,
          household == fixed )
      . assert(_ == (true, true, false, 8, true, true))

      test(m"a fixed set of characters is read through a perfect hash"):
        val vowels = Set.fixed('a', 'e', 'i', 'o', 'u', 'y')
        (perfect(vowels), vowels.has('o'), vowels.has('b'))
      . assert(_ == (true, true, false))

      test(m"an optimized set of texts is read through a perfect hash"):
        val fast = household.optimize
        (perfect(fast), household.all(fast.has(_)), fast.has(t"Oswald"), fast == household)
      . assert(_ == (true, true, false, true))

      test(m"an optimized set of integers is read through a perfect hash"):
        val primes = Set(2, 3, 5, 7, 11, 13, 17, 19, 23, 29)
        val fast = primes.optimize
        (perfect(fast), fast.has(13), fast.has(15), fast == primes)
      . assert(_ == (true, true, false, true))

      test(m"adding an element to an optimized set gives a set with them all"):
        val more = household.optimize :+ t"Oswald"
        (more.has(t"Oswald"), more.has(t"Lear"), more.size)
      . assert(_ == (true, true, 9))

    suite(m"Maps fixed by a perfect hash of literal keys"):
      def perfect[key, value](map: Map[key, value]): Boolean =
        scala.Universal.cast[Matchable](map).isInstanceOf[proscenium.PerfectMap[?, ?]]

      def worded[key, value](map: Map[key, value]): Boolean =
        scala.Universal.cast[Matchable](map).isInstanceOf[proscenium.PerfectMap.Worded[?, ?]]

      def digested[key, value](map: Map[key, value]): Boolean =
        scala.Universal.cast[Matchable](map).isInstanceOf[proscenium.PerfectMap.Digested[?, ?]]

      val court: Map[Text, Int] =
        Map.fixed
          ( t"Lear" -> 80, t"Cordelia" -> 25, t"Goneril" -> 40, t"Regan" -> 38, t"Kent" -> 48,
            t"Gloucester" -> 60, t"Edgar" -> 28, t"Edmund" -> 27, t"Albany" -> 42,
            t"Cornwall" -> 44, t"Oswald" -> 33 )

      val plain: Map[Text, Int] =
        Map
          ( t"Lear" -> 80, t"Cordelia" -> 25, t"Goneril" -> 40, t"Regan" -> 38, t"Kent" -> 48,
            t"Gloucester" -> 60, t"Edgar" -> 28, t"Edmund" -> 27, t"Albany" -> 42,
            t"Cornwall" -> 44, t"Oswald" -> 33 )

      test(m"a fixed map of texts is read through a perfect hash"):
        perfect(court)
      . assert(_ == true)

      test(m"a fixed map equals the ordinary map of the same entries"):
        court == plain && plain == court && Universal.hashCode(court) == Universal.hashCode(plain)
      . assert(_ == true)

      test(m"a fixed map finds every key and no other"):
        ( plain.all { entry => court.at(entry(0)) == entry(1) },
          court.at(t"Fool"),
          court.at(t""),
          court.defines(t"Lears") )
      . assert(_ == (true, Unset, Unset, false))

      test(m"a fixed map's values are computed where it is made"):
        val base = 100
        val ages = Map.fixed(1 -> (base + 1), 2 -> (base + 2), 3 -> (base + 3), 4 -> (base + 4),
            5 -> (base + 5), 6 -> (base + 6))

        (perfect(ages), ages.at(4), ages.at(7))
      . assert(_ == (true, 104, Unset))

      test(m"a fixed map of characters is read through a perfect hash"):
        val vowels = Map.fixed('a' -> 1, 'e' -> 2, 'i' -> 3, 'o' -> 4, 'u' -> 5, 'y' -> 6)
        (perfect(vowels), vowels.at('o'), vowels.at('b'))
      . assert(_ == (true, 4, Unset))

      test(m"a fixed map of two entries is read through a perfect hash too"):
        val few = Map.fixed(t"Lear" -> 80, t"Kent" -> 48)
        (perfect(few), few.at(t"Kent"), few.at(t"Edgar"), few == Map(t"Lear" -> 80, t"Kent" -> 48))
      . assert(_ == (true, 48, Unset, true))

      test(m"a fixed map large enough to need a displacement table finds every key"):
        val lines =
          Map.fixed
            ( t"a01" -> 1, t"b02" -> 2, t"c03" -> 3, t"d04" -> 4, t"e05" -> 5, t"f06" -> 6,
              t"g07" -> 7, t"h08" -> 8, t"i09" -> 9, t"j10" -> 10, t"k11" -> 11, t"l12" -> 12,
              t"m13" -> 13, t"n14" -> 14, t"o15" -> 15, t"p16" -> 16, t"q17" -> 17, t"r18" -> 18,
              t"s19" -> 19, t"t20" -> 20, t"u21" -> 21, t"v22" -> 22, t"w23" -> 23, t"x24" -> 24,
              t"y25" -> 25, t"z26" -> 26, t"A27" -> 27, t"B28" -> 28, t"C29" -> 29, t"D30" -> 30,
              t"E31" -> 31, t"F32" -> 32, t"G33" -> 33, t"H34" -> 34, t"I35" -> 35, t"J36" -> 36,
              t"K37" -> 37, t"L38" -> 38, t"M39" -> 39, t"N40" -> 40, t"O41" -> 41, t"P42" -> 42,
              t"Q43" -> 43, t"R44" -> 44, t"S45" -> 45, t"T46" -> 46, t"U47" -> 47 )

        ( perfect(lines), lines.all { entry => lines.at(entry(0)) == entry(1) },
          lines.at(t"h08"), lines.at(t"U47"), lines.at(t"V48"), lines.fold(0) { (total, entry) => total + entry(1) } )
      . assert(_ == (true, true, 8, 47, Unset, 1128))

      test(m"defining a key on a fixed map gives a map with them all"):
        court.define(t"Fool", 30) == plain.define(t"Fool", 30)
      . assert(_ == true)

      test(m"a fixed map of texts is read by their digests"):
        (digested(court), worded(court))
      . assert(_ == (true, false))

      test(m"a fixed map of integers is read by their words"):
        val acts = Map.fixed(1 -> t"one", 2 -> t"two", 3 -> t"three", 4 -> t"four", 5 -> t"five")
        (worded(acts), acts.at(3), acts.at(6))
      . assert(_ == (true, t"three", Unset))

      // "Aa" and "BB" have the same hash code, as do "AaAa", "AaBB", "BBAa" and "BBBB".
      test(m"texts with the same hash code are separated by a seeded hash"):
        val same = Map.fixed(t"Aa" -> 1, t"BB" -> 2, t"AaAa" -> 3, t"AaBB" -> 4, t"BBAa" -> 5, t"BBBB" -> 6)
        val seeded = scala.Universal.cast[proscenium.PerfectMap.Digested[Text, Int]](same).seed

        ( perfect(same), seeded != 0L, same.at(t"Aa"), same.at(t"BB"), same.at(t"BBBB"),
          same.at(t"AaAb"), same == Map(t"Aa" -> 1, t"BB" -> 2, t"AaAa" -> 3, t"AaBB" -> 4,
              t"BBAa" -> 5, t"BBBB" -> 6) )
      . assert(_ == (true, true, 1, 2, 6, Unset, true))
