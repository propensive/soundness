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
package rudiments

import soundness.*
import soundness.collationComparable
import soundness.collations.codepointCollation
import proscenium.dysasymptotics.{linearAccess, linearSize} // the suite indexes small lists
import proscenium.dysasymptotics.linearEdit // single edits are what these suites build their fixtures with
import soundness.sortingAlgorithms.timsort

case class Person(name: Text, age: Int) derives Discernible

sealed trait Casket

object Tests extends Suite("core", m"Rudiments Tests"):
  def run(): Unit =

    test(m"Dual extraction"):
      object AsInt:
        def unapply(x: String): Option[Char] = Some('I')

      object AsLong:
        def unapply(x: String): Option[Char] = Some('J')

      "123" match
        case AsInt(x) & AsLong(y) => (x, y)
        case _                    => ('X', 'X')
    . assert(_ == ('I', 'J'))

    suite(m"has tests"):
      test(m"List membership via has"):
        List(1, 2, 3).has(2)
      . assert(_ == true)

      test(m"List non-membership via has"):
        List(1, 2, 3).has(4)
      . assert(_ == false)

      test(m"Sequence[Int] has is membership, not index validity"):
        Sequence(10, 20, 30).has(2)
      . assert(_ == false)

      test(m"Range has is membership, not index validity"):
        (100 to 110).has(5)
      . assert(_ == false)

      test(m"Range has positive membership"):
        (100 to 110).has(105)
      . assert(_ == true)

      test(m"Set has element"):
        Set(1, 2, 3).has(2)
      . assert(_ == true)

      test(m"Set has missing element"):
        Set(1, 2, 3).has(4)
      . assert(_ == false)

      test(m"frozen array element membership"):
        Array(1, 2, 3).has(2)
      . assert(_ == true)

      test(m"frozen array missing element"):
        Array(1, 2, 3).has(4)
      . assert(_ == false)

      test(m"Array element membership"):
        Inclusive.array[Int]
          . has(java.util.Arrays.copyOf(scala.Array(1, 2, 3), 3).nn, 2)
      . assert(_ == true)

      test(m"Map key membership"):
        Map(t"a" -> 1, t"b" -> 2).defines(t"a")
      . assert(_ == true)

      test(m"Map missing key"):
        Map(t"a" -> 1, t"b" -> 2).defines(t"c")
      . assert(_ == false)

    suite(m"Keyed each tests"):
      test(m"a map's each gives a key and a value apart"):
        var total = 0
        Map(1 -> 10, 2 -> 20).each: (key, value) =>
          total += key*value

        total
      . assert(_ == 50)

      test(m"a map's each gives an entry as a pair to a lambda of one"):
        var total = 0
        Map(1 -> 10, 2 -> 20).each: entry =>
          total += entry(0) + entry(1)

        total
      . assert(_ == 33)

      test(m"a ledger's each gives a key and a value apart, in order"):
        var seen: List[Text] = Nil
        Ledger(t"Cordelia" -> 3, t"Goneril" -> 1, t"Regan" -> 2).each: (name, rank) =>
          seen = seen :+ t"$name$rank"

        seen
      . assert(_ == List(t"Cordelia3", t"Goneril1", t"Regan2"))

      test(m"a list of pairs still gives each pair untupled"):
        var total = 0
        List((1, 10), (2, 20)).each: (left, right) =>
          total += left*right

        total
      . assert(_ == 50)

    suite(m"Mapping tests"):
      // The `Map[…]`/`Set[…]` ascriptions are the established pattern for opaque-alias
      // literals (a bare literal in a receiver position mis-elaborates).
      test(m"List map preserves shape"):
        val xs: List[Int] = List(1, 2, 3)
        xs.map(_ + 1)
      . assert(_ == List(2, 3, 4))

      test(m"Set map preserves shape"):
        val xs: Set[Int] = Set(1, 2, 3)
        xs.map(_ + 1)
      . assert(_ == Set(2, 3, 4))

      test(m"Map map transforms values, preserving keys"):
        val m: Map[Text, Int] = Map(t"a" -> 1, t"b" -> 2)
        m.map(_ + 10)
      . assert(_ == Map(t"a" -> 11, t"b" -> 12))

      test(m"Map map operand is the value, not the pair"):
        val m: Map[Text, Int] = Map(t"a" -> 1, t"b" -> 2)
        m.map(_*2)
      . assert(_ == Map(t"a" -> 2, t"b" -> 4))

      test(m"remap transforms entries pairwise into a Map"):
        val m: Map[Text, Int] = Map(t"a" -> 1, t"b" -> 2)
        m.remap { (key, value) => value -> key }
      . assert(_ == Map(1 -> t"a", 2 -> t"b"))

    suite(m"Query tests"):
      test(m"minimize finds the element with the least key"):
        val xs: List[Text] = List(t"epsilon", t"mu", t"beta")
        xs.minimize(_.length)
      . assert(_ == t"mu")

      test(m"maximize finds the element with the greatest key"):
        val xs: List[Text] = List(t"epsilon", t"mu", t"beta")
        xs.maximize(_.length)
      . assert(_ == t"epsilon")

      test(m"minimize of empty is Unset"):
        val xs: List[Int] = List()
        xs.minimize(identity(_))
      . assert(_ == Unset)

      test(m"maximize keeps the first of equal keys"):
        val xs: List[Text] = List(t"ab", t"cd", t"e")
        xs.maximize(_.length)
      . assert(_ == t"ab")

      test(m"minimize orders by any Comparable key"):
        val xs: List[Person] = List(Person(t"Romeo", 16), Person(t"Juliet", 13))
        xs.minimize(_.name.s)
      . assert(_ == Person(t"Juliet", 13))

      test(m"last on an occupied chain demands the unbounded acknowledgement"):
        import proscenium.dysasymptotics.unboundedSize
        val xs: Chain[Int] = Chain(1, 2, 3)
        xs.last
      . assert(_ == 3)

    suite(m"Lazy Chain segment tests"):
      test(m"keep bounds an infinite chain"):
        Chain.iterate(1)(_ + 1).keep(3).to[List]
      . assert(_ == List(1, 2, 3))

      test(m"keep by predicate bounds an infinite chain"):
        Chain.iterate(1)(_ + 1).keep(_ < 4).to[List]
      . assert(_ == List(1, 2, 3))

      test(m"skip advances into an infinite chain"):
        Chain.iterate(1)(_ + 1).skip(2).keep(2).to[List]
      . assert(_ == List(3, 4))

      test(m"skip by predicate advances into an infinite chain"):
        Chain.iterate(1)(_ + 1).skip(_ < 3).keep(2).to[List]
      . assert(_ == List(3, 4))

      test(m"keep beyond the end clips"):
        Chain(1, 2).keep(5).to[List]
      . assert(_ == List(1, 2))

      test(m"skip beyond the end is empty"):
        Chain(1, 2).skip(5).to[List]
      . assert(_ == List())

      test(m"keep forces only the elements demanded"):
        var forced = 0
        Chain.continually { forced += 1; forced }.keep(3).to[List]
        forced
      . assert(_ == 3)

      test(m"prim reads the head of an infinite chain"):
        Chain.iterate(1)(_ + 1).head
      . assert(_ == 1)

      test(m"head of an empty chain is Unset"):
        val chain: Chain[Int] = Chain()
        chain.head
      . assert(_ == Unset)

    suite(m"Size and count tests"):
      test(m"Set size is ungated"):
        val xs: Set[Int] = Set(1, 2, 3)
        xs.size
      . assert(_ == 3)

      test(m"List size demands the linear acknowledgement"):
        val xs: List[Int] = List(1, 2, 3)
        xs.size
      . assert(_ == 3)

      test(m"count by predicate"):
        val xs: List[Int] = List(1, 2, 3, 4)
        xs.count(_%2 == 0)
      . assert(_ == 2)

      test(m"count of a specific element is spelt with equality"):
        val xs: List[Int] = List(1, 2, 2, 3)
        xs.count(_ == 2)
      . assert(_ == 2)

    suite(m"Sized tests"):
      test(m"a literal fill carries its length and reads a literal ordinal totally"):
        val xs = Array.fill(4)(7)
        xs(Ter)
      . assert(_ == 7)

      test(m"a literal tabulate carries its length"):
        Array.tabulate(5)(_*10)(Quin)
      . assert(_ == 40)

      test(m"a literal cardinal makes a literal-typed ordinal"):
        Array.fill(512)(0.toByte)(156.z)
      . assert(_ == 0.toByte)

      test(m"Data.fill brands its length"):
        Data.fill(8)(_.toByte)(Sept)
      . assert(_ == 6.toByte)

      test(m"a concatenation's length is the sum"):
        Array.concat(Array.fill(2)(1), Array.fill(3)(2))(Quin)
      . assert(_ == 2)

      test(m"sized checks a length once and records it"):
        Array(1, 2, 3, 4).sized[4].let(_(Quat))
      . assert(_ == 4)

      test(m"sized is absent for the wrong length"):
        Array(1, 2, 3).sized[4].absent
      . assert(_ == true)

      test(m"a literal ordinal beyond the proven length does not compile"):
        demilitarize:
          Array.fill(3)(1)(3.z)
        . map: error =>
            Universal.toString(error.message).contains("beyond the array's proven length")
      . assert(_ == List(true))

      test(m"a named ordinal beyond the proven length does not compile"):
        demilitarize:
          Array.fill(3)(1)(Quat)
        . map: error =>
            Universal.toString(error.message).contains("beyond the array's proven length")
      . assert(_ == List(true))

      test(m"a literal length is a proof the type records"):
        val xs = Array.fill(4)(7)
        summon[xs.type <:< Sized[4]]
        xs(Quat)
      . assert(_ == 7)

      test(m"a sized array still has its size"):
        Array.fill(4)(7).size
      . assert(_ == 4)

      test(m"a sized array still reads a variable ordinal as an Optional"):
        val index = Ter
        Array.fill(4)(7).at(index)
      . assert(_ == 7)

      test(m"a sized array still has a last element"):
        Array.tabulate(4)(_ * 2).last
      . assert(_ == 6)

      test(m"a sized array still converts to a list"):
        Array.fill(3)(2).to[List]
      . assert(_ == List(2, 2, 2))

      test(m"a val length is not a proof: the array is unbranded"):
        demilitarize:
          val n = 4
          val xs = Array.fill(n)(7)
          summon[xs.type <:< Sized[?]]
        . map(error => Universal.toString(error.message).contains("Cannot prove"))
      . assert(_ == List(true))

    suite(m"last and lead tests"):
      test(m"last of a sequence"):
        val xs: Sequence[Int] = Sequence(1, 2, 3)
        xs.last
      . assert(_ == 3)

      test(m"lead is everything but the last"):
        val xs: Sequence[Int] = Sequence(1, 2, 3)
        xs.occupied.lay(Sequence[Int]())(_.lead)
      . assert(_ == Sequence(1, 2))

      test(m"last of a list demands the linear acknowledgement"):
        val xs: List[Int] = List(1, 2, 3)
        xs.last
      . assert(_ == 3)

      test(m"lead of a list"):
        val xs: List[Int] = List(1, 2, 3)
        xs.occupied.lay(List[Int]())(_.lead)
      . assert(_ == List(1, 2))

      test(m"lead then last reconstitutes the whole"):
        val xs: List[Int] = List(1, 2, 3)
        xs.occupied.lay(List[Int]()) { xs => xs.lead :+ xs.last }
      . assert(_ == List(1, 2, 3))

      test(m"last adapts: an unproven receiver yields an Optional"):
        val xs: Sequence[Int] = Sequence(1, 2, 3)
        val result: Optional[Int] = xs.last
        result
      . assert(_ == 3)

      test(m"last of an empty unproven receiver is Unset"):
        val xs: Sequence[Int] = Sequence()
        xs.last
      . assert(_ == Unset)

      test(m"last adapts: a Populated receiver yields the element itself"):
        val xs: Sequence[Int] = Sequence(1, 2, 3)
        // Typed as `Int`, not `Optional[Int]`: the ascription is the assertion.
        xs.occupied.lay(0): xs =>
          val total: Int = xs.last
          total
      . assert(_ == 3)

      test(m"last of an unproven list still demands the linear acknowledgement"):
        val xs: List[Int] = List(1, 2, 3)
        xs.last
      . assert(_ == 3)

      test(m"the ordinal-prefix operation is now `prefix`"):
        val xs: Sequence[Int] = Sequence(10, 20, 30)
        val interval: Interval = xs.prefix(_ => true)
        interval.limit.n0
      . assert(_ == 3)

    suite(m"A queue"):
      def watch(): Queue[Text]^ =
        val queue = Queue[Text]()
        queue.add(t"Francisco")
        queue.add(t"Bernardo")
        queue.add(t"Marcellus")
        queue

      test(m"elements are taken in the order they were added"):
        val queue = watch()
        (queue.take(), queue.take(), queue.take())
      . assert(_ == (t"Francisco", t"Bernardo", t"Marcellus"))

      test(m"the front of a queue is read without being taken"):
        val queue = watch()
        (queue.head, queue.size)
      . assert(_ == (t"Francisco", 3))

      test(m"the back of a queue is read without being taken"):
        watch().last
      . assert(_ == t"Marcellus")

      test(m"an empty queue has neither a front nor a back"):
        val queue = Queue[Text]()
        (queue.head, queue.last)
      . assert(_ == (Unset, Unset))

      test(m"an element put at the front is the next taken"):
        val queue = watch()
        queue.prepend(t"Horatio")
        queue.take()
      . assert(_ == t"Horatio")

      test(m"the newest element is pulled from the back"):
        val queue = watch()
        (queue.pull(), queue.size)
      . assert(_ == (t"Marcellus", 2))

      test(m"taking from an empty queue is an error"):
        try
          Queue[Text]().take()
          t"taken"
        catch case error: java.util.NoSuchElementException => t"empty"
      . assert(_ == t"empty")

      test(m"a queue of integers goes round its array and grows"):
        val queue = Queue[Int]()
        var total = 0L
        var next = 0

        // Bounded by the rounds.
        while next < 1000 do
          queue.add(next)
          queue.add(next + 1)
          queue.add(next + 2)
          total += queue.take()
          next += 3

        // Bounded by the size.
        while queue.size > 0 do total += queue.take()
        total
      . assert(_ == 501501L)

      test(m"every element of a queue which has gone round is visited in order"):
        val queue = Queue[Int]()
        Interval.zerary(0, 6).each: ordinal => queue.add(ordinal.n0)
        queue.take()
        queue.take()
        Interval.zerary(6, 10).each: ordinal => queue.add(ordinal.n0)
        val seen = Buffer[Int]()
        queue.each(seen.add(_))
        Sequence.freeze(seen)
      . assert(_ == Sequence(2, 3, 4, 5, 6, 7, 8, 9))

      test(m"a queue of integers agrees with a deque through random use"):
        val queue = Queue[Int]()
        val deque = new java.util.ArrayDeque[java.lang.Integer]()
        val random = new java.util.Random(1606L)
        var agreed = true
        var step = 0

        // Bounded by the steps.
        while step < 200000 do
          random.nextInt(12) match
            case 0 | 1 | 2 | 3 =>
              queue.add(step)
              deque.addLast(java.lang.Integer.valueOf(step))

            case 4 | 5 =>
              queue.prepend(step)
              deque.addFirst(java.lang.Integer.valueOf(step))

            case 6 | 7 | 8 =>
              if deque.size > 0 then agreed &&= queue.take() == deque.pollFirst().nn.intValue

            case 9 =>
              if deque.size > 0 then agreed &&= queue.pull() == deque.pollLast().nn.intValue

            case 10 =>
              if deque.size > 0 then
                agreed &&= queue(0) == deque.peekFirst().nn.intValue
                agreed &&= queue(deque.size - 1) == deque.peekLast().nn.intValue

            case _ =>
              if random.nextInt(500) == 0 then
                queue.clear()
                deque.clear()

          agreed &&= queue.size == deque.size
          step += 1

        agreed
      . assert(_ == true)

      test(m"a queue of text agrees with a deque through random use"):
        val queue = Queue[Text]()
        val deque = new java.util.ArrayDeque[Text]()
        val random = new java.util.Random(1623L)
        var agreed = true
        var step = 0

        // Bounded by the steps.
        while step < 200000 do
          val text = java.lang.Integer.toString(step).nn.tt

          random.nextInt(10) match
            case 0 | 1 | 2 | 3 =>
              queue.add(text)
              deque.addLast(text)

            case 4 =>
              queue.prepend(text)
              deque.addFirst(text)

            case 5 | 6 | 7 =>
              if deque.size > 0 then agreed &&= queue.take() == deque.pollFirst().nn

            case 8 =>
              if deque.size > 0 then agreed &&= queue.pull() == deque.pollLast().nn

            case _ =>
              var seen = 0
              queue.each { _ => seen += 1 }
              agreed &&= seen == deque.size

              if random.nextInt(100) == 0 then
                queue.clear()
                deque.clear()

          agreed &&= queue.size == deque.size
          step += 1

        agreed
      . assert(_ == true)

      test(m"a queue which is cleared is empty and may be filled again"):
        val queue = watch()
        queue.clear()
        queue.add(t"Hamlet")
        (queue.size, queue.take())
      . assert(_ == (1, t"Hamlet"))

    suite(m"A buffer"):
      def court(): Buffer[Text]^ =
        val buffer = Buffer[Text]()
        buffer.add(t"Lear")
        buffer.add(t"Kent")
        buffer.add(t"Edgar")
        buffer.add(t"Oswald")
        buffer

      test(m"the place of the first element a predicate holds for"):
        court().where(_.length == 5)
      . assert(_ == Ter)

      test(m"no place is found for a predicate which holds for nothing"):
        court().where(_.length == 9)
      . assert(_ == Unset)

      test(m"the first element a predicate holds for is sought"):
        court().seek(_.length == 6)
      . assert(_ == t"Oswald")

      test(m"the last element of a buffer is read"):
        court().last
      . assert(_ == t"Oswald")

      test(m"an empty buffer has no last element"):
        Buffer[Text]().last
      . assert(_ == Unset)

      test(m"a buffer has an element it was given"):
        val buffer = court()
        (buffer.has(t"Kent"), buffer.has(t"Goneril"))
      . assert(_ == (true, false))

      test(m"a buffer is sorted in place"):
        val buffer = court()
        buffer.sort()
        Sequence.freeze(buffer)
      . assert(_ == Sequence(t"Edgar", t"Kent", t"Lear", t"Oswald"))

      test(m"a buffer of integers is sorted in place and stays unboxed"):
        val buffer = Buffer[Int]()
        Sequence(31, 4, 15, 9, 26, 5).each(buffer.add(_))
        buffer.sort()
        Sequence.freeze(buffer)
      . assert(_ == Sequence(4, 5, 9, 15, 26, 31))

      test(m"a scroll is sorted in place, as far as it has been filled"):
        val scroll = Scroll[Text](64)
        Sequence(t"Lear", t"Kent", t"Oswald", t"Edgar").each(scroll.append(_))
        scroll.sort()
        (scroll.length, scroll(0), scroll(1), scroll(2), scroll(3))
      . assert(_ == (4, t"Edgar", t"Kent", t"Lear", t"Oswald"))

      test(m"a scroll of integers is sorted in place"):
        val scroll = Scroll[Int]()
        Sequence(31, 4, 15, 9, 26, 5).each(scroll.append(_))
        scroll.sort()
        (scroll.length, scroll(0), scroll(2), scroll(5))
      . assert(_ == (6, 4, 9, 31))

      test(m"ordering by a key keeps elements of one key as they were"):
        val buffer = court()
        buffer.order(_.length)
        Sequence.freeze(buffer)
      . assert(_ == Sequence(t"Lear", t"Kent", t"Edgar", t"Oswald"))

      test(m"a long buffer is sorted across its leaves"):
        val buffer = Buffer[Int]()
        var index = 0

        while index < 5000 do
          buffer.add((index*7919)%5000)
          index += 1

        buffer.sort()
        (buffer.size, buffer.read(0), buffer.read(2500), buffer.read(4999))
      . assert(_ == (5000, 0, 2500, 4999))

      test(m"a sequence is added to the end of a buffer"):
        val buffer = court()
        buffer.extend(Sequence(t"Regan", t"Goneril"))
        Sequence.freeze(buffer)
      . assert(_ == Sequence(t"Lear", t"Kent", t"Edgar", t"Oswald", t"Regan", t"Goneril"))

      test(m"a buffer emptied and filled again holds only the new elements"):
        val buffer = court()
        buffer.clear()
        buffer.add(t"Cordelia")
        Sequence.freeze(buffer)
      . assert(_ == Sequence(t"Cordelia"))

      test(m"elements taken from the end of a long buffer come in reverse"):
        val buffer = Buffer[Int]()
        var index = 0

        while index < 200 do
          buffer.add(index)
          index += 1

        var total = 0
        var ordered = true

        while buffer.size > 50 do
          val taken = buffer.pull()
          ordered = ordered && taken == buffer.size
          total += taken

        (ordered, total, buffer.last)
      . assert(_ == (true, 18675, 49))

    suite(m"reap and omit tests"):
      test(m"reap transforms the first match"):
        val xs: List[Int] = List(1, 2, 3, 4)
        xs.reap { case n if n%2 == 0 => n*10 }
      . assert(_ == 20)

      test(m"reap without a match is Unset"):
        val xs: List[Int] = List(1, 3)
        xs.reap { case n if n%2 == 0 => n*10 }
      . assert(_ == Unset)

      test(m"omit removes a map key"):
        val m: Map[Text, Int] = Map(t"a" -> 1, t"b" -> 2)
        m.omit(t"b")
      . assert(_ == Map(t"a" -> 1))

      test(m"omit of an absent key changes nothing"):
        val m: Map[Text, Int] = Map(t"a" -> 1)
        m.omit(t"z")
      . assert(_ == Map(t"a" -> 1))

      test(m"maps concatenate right-biased"):
        val left: Map[Text, Int] = Map(t"a" -> 1, t"b" -> 2)
        val right: Map[Text, Int] = Map(t"b" -> 20, t"c" -> 3)
        left + right
      . assert(_ == Map(t"a" -> 1, t"b" -> 20, t"c" -> 3))

    suite(m"Set algebra tests"):
      test(m"intersect keeps common elements"):
        val xs: Set[Int] = Set(1, 2, 3)
        xs.intersect(Set(2, 3, 4))
      . assert(_ == Set(2, 3))

      test(m"except removes the other set's elements"):
        val xs: Set[Int] = Set(1, 2, 3)
        xs.except(Set(2))
      . assert(_ == Set(1, 3))

      test(m"union is concatenation"):
        val xs: Set[Int] = Set(1, 2)
        val ys: Set[Int] = Set(2, 3)
        xs + ys
      . assert(_ == Set(1, 2, 3))

    suite(m"Multiset algebra on ordered collections"):
      test(m"except removes one occurrence for each in the operand"):
        val after: List[Int] = List(1, 2, 2, 3, 2)
        val before: List[Int] = List(2, 3)
        after.except(before)
      . assert(_ == List(1, 2, 2))

      test(m"except keeps the order of the left operand"):
        val words: List[Text] = List(t"d", t"a", t"c", t"b")
        val gone: List[Text] = List(t"a")
        words.except(gone)
      . assert(_ == List(t"d", t"c", t"b"))

      test(m"except counts what is new between two runs"):
        val before: List[Text] = List(t"warn", t"warn", t"note")
        val after: List[Text] = List(t"warn", t"warn", t"warn", t"note", t"halt")
        after.except(before)
      . assert(_ == List(t"warn", t"halt"))

      test(m"intersect keeps an element as often as it occurs in both"):
        val left: List[Int] = List(1, 2, 2, 2, 3)
        val right: List[Int] = List(2, 2, 4)
        left.intersect(right)
      . assert(_ == List(2, 2))

      test(m"except on a Sequence is a multiset difference"):
        val left: Sequence[Int] = Sequence(1, 1, 2)
        val right: Sequence[Int] = Sequence(1)
        left.except(right)
      . assert(_ == Sequence(1, 2))

      test(m"intersect on a Sequence is a multiset intersection"):
        val left: Sequence[Int] = Sequence(1, 1, 2)
        val right: Sequence[Int] = Sequence(1, 1, 1)
        left.intersect(right)
      . assert(_ == Sequence(1, 1))

      test(m"except on a Chain is a multiset difference"):
        val left: Chain[Int] = Chain(1, 1, 2)
        val right: Chain[Int] = Chain(1)
        left.except(right).to[List]
      . assert(_ == List(1, 2))

      test(m"except on literal lists resolves"):
        List(1, 2, 2).except(List(2))
      . assert(_ == List(1, 2))

    suite(m"Searching sorted elements"):
      case class Player(name: Text, age: Int)

      val players: List[Player] =
        List(Player(t"Viola", 19), Player(t"Orsino", 31), Player(t"Feste", 44), Player(t"Maria", 28),
            Player(t"Olivia", 24))

      val cast = Sorting(players)(_.name)

      test(m"a Sorting holds its elements in the order of their keys"):
        cast.elements.to[List].map(_.name)
      . assert(_ == List(t"Feste", t"Maria", t"Olivia", t"Orsino", t"Viola"))

      test(m"locate finds the position of a key"):
        cast.locate(t"Olivia")
      . assert(_ == 2.z)

      test(m"locate gives Unset for a key which is not there"):
        cast.locate(t"Malvolio")
      . assert(_.absent)

      test(m"find gives the element with a key"):
        cast.find(t"Feste").let(_.age)
      . assert(_ == 44)

      test(m"defines says whether a key is there"):
        (cast.defines(t"Viola"), cast.defines(t"Sebastian"))
      . assert(_ == (true, false))

      test(m"lowerBound is where a missing key would be inserted"):
        cast.lowerBound(t"N")
      . assert(_ == 2.z)

      test(m"lowerBound of a key past every element is after the last"):
        cast.lowerBound(t"Z")
      . assert(_ == 5.z)

      test(m"lowerBound of a key before every element is the first position"):
        cast.lowerBound(t"A")
      . assert(_ == 0.z)

      test(m"lowerBound and upperBound span the elements with equal keys"):
        val ages = Sorting(List(3, 1, 2, 2, 5, 2))
        (ages.lowerBound(2), ages.upperBound(2))
      . assert(_ == (1.z, 4.z))

      test(m"locate finds the first of several equal keys"):
        val ages: Sorting[Int, Int] = Sorting(List(3, 1, 2, 2, 5, 2))
        ages.locate(2)
      . assert(_ == 1.z)

      test(m"a Sorting can be sorted by a key which is not unique"):
        val byAge = Sorting(players)(_.age/10)
        (byAge.lowerBound(2), byAge.upperBound(2))
      . assert(_ == (1.z, 3.z))

      test(m"an empty Sorting locates nothing"):
        val none: Sorting[Int, Int] = Sorting(List[Int]())
        (none.locate(1), none.lowerBound(1), none.size)
      . assert(_ == (Unset, 0.z, 0))

      test(m"a Sorting is traversed in order"):
        var names: List[Text] = Nil
        cast.each { player => names = player.name :: names }
        names.reverse
      . assert(_ == List(t"Feste", t"Maria", t"Olivia", t"Orsino", t"Viola"))

      test(m"a Sorting has a size"):
        cast.size
      . assert(_ == 5)

      test(m"every element of a large Sorting is located"):
        val numbers: Sorting[Int, Int] = Sorting((0 until 1000).map(_*3).to(List))
        (0 until 1000).all { index => numbers.locate(index*3) == index.z }
      . assert(_ == true)

    suite(m"Maps with keys kept by a chosen equality"):
      case class Role(name: Text) derives Discernible

      val first: Role = Role(t"Viola")
      val second: Role = Role(t"Viola")

      test(m"a map's keys are the same when they are equal, unless another policy is chosen"):
        val map: Map[Role, Int] = Map.build[Role, Int]: map =>
          map(first) = 1
          map(second) = 2

        (map.size, map.at(first))
      . assert(_ == (1, 2))

      test(m"with identity equality, equal keys in different places stay distinct"):
        import equalities.identityEquality

        val map: Map[Role, Int] = Map.build[Role, Int]: map =>
          map(first) = 1
          map(second) = 2

        (map.size, map.at(first), map.at(second))
      . assert(_ == (2, 1, 2))

      test(m"an identity map does not find an equal key which is another object"):
        import equalities.identityEquality
        val map: Map[Role, Int] = Map.build[Role, Int] { map => map(first) = 1 }
        (map.at(first), map.at(Role(t"Viola")), map.defines(second))
      . assert(_ == (1, Unset, false))

      test(m"an identity map keeps its policy when a key is added"):
        val map: Map[Role, Int] =
          import equalities.identityEquality
          Map.build[Role, Int] { map => map(first) = 1 }

        val more: Map[Role, Int] = map.define(second, 2)
        (more.size, more.at(first), more.at(second))
      . assert(_ == (2, 1, 2))

      test(m"an identity map keeps its policy when a key is removed"):
        val map: Map[Role, Int] =
          import equalities.identityEquality

          Map.build[Role, Int]: map =>
            map(first) = 1
            map(second) = 2

        val fewer: Map[Role, Int] = map.omit(second)
        (fewer.size, fewer.at(first), fewer.at(second))
      . assert(_ == (1, 1, Unset))

      test(m"an identity map keeps its policy when its values are mapped"):
        val map: Map[Role, Int] =
          import equalities.identityEquality

          Map.build[Role, Int]: map =>
            map(first) = 1
            map(second) = 2

        val tens: Map[Role, Int] = map.map(_*10)
        (tens.size, tens.at(first), tens.at(second))
      . assert(_ == (2, 10, 20))

      test(m"an identity map keeps its policy when another is added to it"):
        val map: Map[Role, Int] =
          import equalities.identityEquality
          Map.build[Role, Int] { map => map(first) = 1 }

        val sum: Map[Role, Int] = map + Map(second -> 2)
        (sum.size, sum.at(first), sum.at(second))
      . assert(_ == (2, 1, 2))

      test(m"an identity map is traversed over every key"):
        import equalities.identityEquality

        val map: Map[Role, Int] = Map.build[Role, Int]: map =>
          map(first) = 1
          map(second) = 2

        var total: Int = 0
        map.each { (role, number) => total += number }
        total
      . assert(_ == 3)

      test(m"writing a key twice to an identity map keeps one entry"):
        import equalities.identityEquality

        val map: Map[Role, Int] = Map.build[Role, Int]: map =>
          map(first) = 1
          map(first) = 5

        (map.size, map.at(first))
      . assert(_ == (1, 5))

      test(m"a builder for an identity map answers by identity while it is filled"):
        import equalities.identityEquality
        var seen: (Boolean, Boolean, Int) = (false, false, 0)

        Map.build[Role, Int]: map =>
          map(first) = 1
          seen = (map.defines(first), map.defines(second), map.size)

        seen
      . assert(_ == (true, false, 1))

      test(m"keys can be kept by an equality written for them"):
        given Text is Discernible = Discernible.by[Text](_.lower.s)

        val map: Map[Text, Int] = Map.build[Text, Int]: map =>
          map(t"Viola") = 1
          map(t"VIOLA") = 2
          map(t"Feste") = 3

        (map.size, map.at(t"viola"), map.at(t"FESTE"), map.at(t"Maria"))
      . assert(_ == (2, 2, 3, Unset))

      test(m"a map of many identity keys finds each of them"):
        import equalities.identityEquality
        val roles: List[Role] = (0 until 500).map { index => Role(t"Viola") }.to(List)
        val map: Map[Role, Int] = Map.build[Role, Int] { map => roles.each { role => map(role) = 1 } }
        (map.size, roles.all(map.defines(_)))
      . assert(_ == (500, true))

    suite(m"Keyed tests"):
      test(m"Map keys are a Set"):
        val m: Map[Text, Int] = Map(t"a" -> 1, t"b" -> 2)
        m.keys
      . assert(_ == Set(t"a", t"b"))

      test(m"Map values are a List"):
        val m: Map[Text, Int] = Map(t"a" -> 1, t"b" -> 2)
        m.values.to[Set]
      . assert(_ == Set(1, 2))

      test(m"Ledger keys are an insertion-ordered List"):
        val ledger: Ledger[Text, Int] = Ledger(t"c" -> 3, t"a" -> 1, t"b" -> 2)
        ledger.keys
      . assert(_ == List(t"c", t"a", t"b"))

      test(m"Ledger values preserve insertion order"):
        val ledger: Ledger[Text, Int] = Ledger(t"c" -> 3, t"a" -> 1, t"b" -> 2)
        ledger.values
      . assert(_ == List(3, 1, 2))

    suite(m"Branded literal tests"):
      // Qualified throughout: in this test module the unqualified `List` resolves to Scala's,
      // so an unqualified suite would test the wrong collection (discovered when the negative
      // cases passed vacuously).
      test(m"a non-empty List literal proves itself: head is bare"):
        val first: Int = proscenium.List(1, 2, 3).head
        first
      . assert(_ == 1)

      test(m"a singleton List literal is branded too"):
        val sole: Int = proscenium.List(42).head
        sole
      . assert(_ == 42)

      test(m"a non-empty Sequence literal proves itself"):
        val first: Int = proscenium.Sequence(5, 6).head
        first
      . assert(_ == 5)

      test(m"an empty List literal is not Populated, so its head is Optional and absent"):
        val xs = proscenium.List[Int]()
        xs.head
      . assert(_ == Unset)

      test(m"a splatted sequence is not Populated, so its head is Optional"):
        val source: proscenium.List[Int] = proscenium.List(1, 2)
        val xs = proscenium.List(source.stdlib*)
        xs.head
      . assert(_ == 1)

      test(m"a branded literal compares with its unbranded self"):
        proscenium.List(1, 2, 3) == (proscenium.List(1) + proscenium.List(2, 3)
            : proscenium.List[Int])
      . assert(_ == true)

    suite(m"Positional access tests"):
      // Positional access beyond the head opens the `linearAccess` gate (imported for the
      // suite); `head` alone stays ungated.
      test(m"at(Sec) reads the second element"):
        val xs: List[Int] = List(10, 20, 30)
        xs.at(Sec)
      . assert(_ == 20)

      test(m"at(Ter) reads the third element"):
        val xs: List[Int] = List(10, 20, 30)
        xs.at(Ter)
      . assert(_ == 30)

      test(m"at(Sec) on a single-element list is unset"):
        val xs: List[Int] = List(10)
        xs.at(Sec)
      . assert(_ == Unset)

      test(m"at(Ter) on a two-element list is unset"):
        val xs: List[Int] = List(10, 20)
        xs.at(Ter)
      . assert(_ == Unset)

    suite(m"Attested tests"):
      test(m"an unsafeAttested ordinal reads bare, with no Optional"):
        import proscenium.dysasymptotics.linearAccess
        val xs: proscenium.List[Int] = proscenium.List(10, 20, 30)

        unsafely:
          // In bounds by construction: the literal above has three elements.
          val third: Int = xs(xs.unsafeAttested(Ter))
          third
      . assert(_ == 30)

      test(m"the block form scopes the attestation"):
        val xs: Sequence[Int] = Sequence(1, 2, 4)

        unsafely:
          // In bounds by construction: the literal above has three elements.
          xs.unsafeAttested(Sec): ordinal =>
            val value: Int = xs(ordinal)
            value
      . assert(_ == 2)

      test(m"an unsafeAttested map key reads bare"):
        val map: Map[Text, Int] = Map(t"one" -> 1, t"two" -> 2)

        unsafely:
          // Defined by construction: the literal above binds the key.
          val value: Int = map(map.unsafeAttested(t"two"))
          value
      . assert(_ == 2)

      test(m"an unsafeAttested interval drives iterate"):
        val xs: Sequence[Int] = Sequence(1, 2, 3, 4)
        var total = 0

        unsafely:
          // Valid by construction: [0, 2) lies within the four-element literal above.
          xs.iterate(Interval.zerary(0, 2).unsafeAttested(xs)): ordinal =>
            total += xs(ordinal)

        total
      . assert(_ == 3)

    suite(m"Definable tests"):
      test(m"define replaces a sequence element positionally"):
        val xs: Sequence[Int] = Sequence(1, 2, 3)
        xs.define(Sec, 20)
      . assert(_ == Sequence(1, 20, 3))

      test(m"define outside the sequence returns it unchanged"):
        val xs: Sequence[Int] = Sequence(1, 2, 3)
        xs.define(Quat, 40)
      . assert(_ == Sequence(1, 2, 3))

      test(m"define replaces a map value by key"):
        val m: Map[Text, Int] = Map(t"a" -> 1, t"b" -> 2)
        m.define(t"b", 20)
      . assert(_ == Map(t"a" -> 1, t"b" -> 20))

      test(m"define adds an absent key"):
        val m: Map[Text, Int] = Map(t"a" -> 1)
        m.define(t"b", 2)
      . assert(_ == Map(t"a" -> 1, t"b" -> 2))

      test(m"define on a list demands the linear-access acknowledgement"):
        import proscenium.dysasymptotics.linearAccess
        val xs: List[Int] = List(1, 2, 3)
        xs.define(Sec, 20)
      . assert(_ == List(1, 20, 3))

      test(m"define outside a list returns it unchanged"):
        import proscenium.dysasymptotics.linearAccess
        val xs: List[Int] = List(1, 2, 3)
        xs.define(Quat, 40)
      . assert(_ == List(1, 2, 3))

      test(m"define replaces a frozen array element"):
        import proscenium.dysasymptotics.linearEdit
        val xs: Array[Int]^{} = Array.tabulate(3)(_ + 1)
        xs.define(Prim, 10).to[List]
      . assert(_ == List(10, 2, 3))

      test(m"omit removes a frozen array element"):
        import proscenium.dysasymptotics.linearEdit
        val xs: Array[Int]^{} = Array.tabulate(4)(_ + 1)
        xs.omit(Sec).to[List]
      . assert(_ == List(1, 3, 4))

      test(m"omit outside a frozen array returns it unchanged"):
        import proscenium.dysasymptotics.linearEdit
        val xs: Array[Int]^{} = Array.tabulate(3)(_ + 1)
        xs.omit(Quat).to[List]
      . assert(_ == List(1, 2, 3))

      test(m"thaw yields a writable copy which freezes back"):
        val xs: Array[Int]^{} = Array.tabulate(3)(_ + 1)
        val copy = Array.thaw(xs)
        copy(0) = 10
        copy(2) = 30
        Array.freeze(copy).to[List]
      . assert(_ == List(10, 2, 30))

      test(m"thaw leaves the source untouched"):
        val xs: Array[Int]^{} = Array.tabulate(3)(_ + 1)
        val copy = Array.thaw(xs)
        copy(1) = 20
        xs.to[List]
      . assert(_ == List(1, 2, 3))

      test(m"three-operand concat splices segments in order"):
        val xs: Array[Int]^{} = Array.tabulate(5)(_ + 1)
        Array.concat(xs.before(Ter), Array(30, 31), xs.after(Ter)).to[List]
      . assert(_ == List(1, 2, 30, 31, 4, 5))

      test(m"three-operand concat accepts empty segments"):
        val xs: Array[Text]^{} = Array(t"a", t"b")
        Array.concat(xs.before(Prim), Array(t"z"), xs.after(Sec)).to[List]
      . assert(_ == List(t"z"))

    suite(m"Ordered reshaping tests"):
      test(m"Map sorts into a Ledger iterating in sorted order"):
        val m: Map[Text, Int] = Map(t"b" -> 2, t"c" -> 3, t"a" -> 1)
        m.order { (key, value) => key }.to[List]
      . assert(_ == List(t"a" -> 1, t"b" -> 2, t"c" -> 3))

      test(m"Map sort result is a Ledger"):
        val m: Map[Text, Int] = Map(t"b" -> 2, t"a" -> 1)
        val sorted: Ledger[Text, Int] = m.order { (key, value) => key }
        sorted.to[List]
      . assert(_ == List(t"a" -> 1, t"b" -> 2))

      test(m"Ledger filter preserves insertion order and shape"):
        val ledger: Ledger[Text, Int] = Ledger(t"c" -> 3, t"a" -> 1, t"b" -> 2)
        val filtered: Ledger[Text, Int] = ledger.filter { (key, value) => value != 1 }
        filtered.to[List]
      . assert(_ == List(t"c" -> 3, t"b" -> 2))

      test(m"Ledger sorts into a Ledger"):
        val ledger: Ledger[Text, Int] = Ledger(t"c" -> 3, t"a" -> 1, t"b" -> 2)
        val sorted: Ledger[Text, Int] = ledger.order { (key, value) => value }
        sorted.to[List]
      . assert(_ == List(t"a" -> 1, t"b" -> 2, t"c" -> 3))

      test(m"Map non-pair stable reshape still yields a List"):
        val m: Map[Text, Int] = Map(t"b" -> 2, t"a" -> 1)
        val traced: List[Int] = m.trace(0) { (total, pair) => total + pair(1) }
        traced
      . assert(_ == List(0, 2, 3))

    suite(m"Confined index tests"):
      val text = t"hello"
      val array = Array(10, 20, 30)

      test(m"Plain `at` returns Optional"):
        text(Prim)
      . assert(_ == 'h')

      test(m"`within` + confined `at` returns a bare element"):
        Ter.within(text).let { i => val c: Char = text(i); c }
      . assert(_ == 'l')

      test(m"`within` returns Unset for an out-of-range Ordinal"):
        Ordinal.zerary(99).within(text)
      . assert(_ == Unset)

      test(m"`iterate` yields confined indices usable with bare `at`"):
        var total = 0
        array.iterate { i => total += array.at(i) }
        total
      . assert(_ == 60)

      test(m"`iterate` over a branded sub-interval visits only that range"):
        var total = 0
        array.iterate(array.prefix(_ => true).capped(2)) { i => total += array.at(i) }
        total
      . assert(_ == 30)

      test(m"`spot` finds the first matching confined index"):
        text.spot { i => text(i) == 'l' }.let { i => i.n0 }
      . assert(_ == 2)

      test(m"`spot` returns Unset when nothing matches"):
        text.spot { i => text(i) == 'z' }
      . assert(_ == Unset)

      test(m"`tail` drops the first element of a collection"):
        (proscenium.List(1, 2, 3): proscenium.List[Int]).tail
      . assert(_ == proscenium.List(2, 3))

      test(m"`tail` of an empty collection is absent"):
        proscenium.List.empty[Int].tail
      . assert(_ == Unset)

      test(m"`tail` drops the first character of a text"):
        text.tail
      . assert(_ == "ello".tt)

      test(m"`spot(after)` resumes the scan from the interval's limit"):
        // text = "hello": first 'l' after the prefix of non-'l's... then scan again past it
        val first = text.prefix { i => text(i) != 'l' }
        text.spot(first) { i => text(i) == 'l' }.let { i => i.n0 }
      . assert(_ == 2)

      test(m"`spot(after)` returns Unset when nothing matches beyond the interval"):
        val all = text.prefix { _ => true }
        text.spot(all) { _ => true }
      . assert(_ == Unset)

      test(m"`prefix(after)` extends the interval through the next run"):
        val aitch = text.prefix { i => text(i) == 'h' }
        val interval: Interval = text.prefix(aitch) { i => text(i) == 'e' }
        ((interval: Interval).start.n0, interval.size)
      . assert(_ == (0, 2))

      test(m"`prefix(after)` with an empty run returns `after` unchanged"):
        val all = text.prefix { _ => true }
        val interval: Interval = text.prefix(all) { _ => true }
        ((interval: Interval).start.n0, interval.size)
      . assert(_ == (0, 5))

      test(m"chained `prefix(after)` scans equal one combined scan"):
        val digits = Array(1, 2, 0, 0, 7)
        val zeros = digits.prefix { i => digits.at(i) != 0 }
        val run = digits.prefix(zeros) { i => digits.at(i) == 0 }
        val combined = digits.prefix { i => digits.at(i) != 7 }
        (run: Interval) == (combined: Interval)
      . assert(_ == true)

      test(m"`lead` spans the matching prefix and stops at the first mismatch"):
        val interval: Interval = text.prefix { i => text(i) != 'l' }
        interval.size
      . assert(_ == 2)

      test(m"`lead` spans the whole extent when everything matches"):
        val interval: Interval = text.prefix { _ => true }
        interval.size
      . assert(_ == 5)

      test(m"`pare` drops the matching suffix, respecting the floor"):
        val digits = Array(3, 7, 0, 0, 0)
        val interval: Interval = digits.pare(1) { i => digits.at(i) == 0 }
        interval.size
      . assert(_ == 2)

      test(m"`pare` never shrinks below its floor"):
        val zeros = Array(0, 0, 0)
        val interval: Interval = zeros.pare(1) { i => zeros.at(i) == 0 }
        interval.size
      . assert(_ == 1)

      test(m"`retrace` visits confined indices in reverse"):
        val builder = java.lang.StringBuilder()
        text.retrace { i => builder.append(text(i)) }
        String(builder).tt
      . assert(_ == t"olleh")

    suite(m"Reserve tests"):
      class Quill extends scala.caps.ExclusiveCapability:
        private val strokes: java.util.concurrent.atomic.AtomicInteger =
          java.util.concurrent.atomic.AtomicInteger(0)

        def stroke(): Int = strokes.incrementAndGet()

      object quills extends Reserve[Quill^{}]:
        protected def make(): Quill^ = new Quill

      test(m"An instance is kept between loans"):
        quills.lend(_.stroke())
        quills.lend(_.stroke())
        quills.lend(_.stroke())
      . assert(_ == 3)

      test(m"A loan made during a loan is of another instance"):
        quills.lend: outer =>
          quills.lend: inner =>
            Universal.eq(outer, inner)
      . assert(!_)

      test(m"An instance is given back when its loan ends in an exception"):
        val before = quills.lend(_.stroke())
        try quills.lend { quill => throw new RuntimeException("blot") } catch case _: Exception => ()
        quills.lend(_.stroke()) - before
      . assert(_ == 1)

      test(m"An instance taken is not lent until it is given back"):
        val taken = quills.take()
        val other = quills.lend(Universal.eq(_, taken))
        quills.give(taken)
        other
      . assert(!_)

      test(m"Each thread has an instance of its own"):
        val here: Int = quills.lend(java.lang.System.identityHashCode(_))
        val there: java.util.concurrent.atomic.AtomicInteger =
          java.util.concurrent.atomic.AtomicInteger(here)

        val runnable: Runnable = () => there.set(quills.lend(java.lang.System.identityHashCode(_)))
        val thread = new Thread(runnable)
        thread.start()
        thread.join()
        here == there.get()
      . assert(!_)

      test(m"A lent instance cannot be the loan's result"):
        demilitarize:
          val kept: Quill^ = quills.lend { quill => quill }
        . map(_.message.tt)
      . assert(_.exists(_.contains(t"outlives its scope")))

      // What an instance took up for one use is let go as it is given back, however the use
      // ended, so that the reserve keeps nothing a use lent it.
      class Inkwell extends scala.caps.ExclusiveCapability:
        private val ink: java.util.concurrent.atomic.AtomicReference[String | Null] =
          java.util.concurrent.atomic.AtomicReference(null)

        def fill(colour: String): Unit = ink.set(colour)
        def drain(): Unit = ink.set(null)
        def filled: Boolean = ink.get() != null

      object inkwells extends Reserve[Inkwell^{}]:
        protected def make(): Inkwell^ = new Inkwell
        override protected def settle(inkwell: Inkwell^): Unit = inkwell.drain()

      test(m"An instance is settled as its loan ends"):
        inkwells.lend(_.fill("sepia"))
        inkwells.lend(_.filled)
      . assert(!_)

      test(m"An instance is settled when its loan ends in an exception"):
        try
          inkwells.lend: inkwell =>
            inkwell.fill("indigo")
            throw new RuntimeException("blot")
        catch case _: Exception => ()

        inkwells.lend(_.filled)
      . assert(!_)

      test(m"An instance given back by hand is settled too"):
        val taken = inkwells.take()
        taken.fill("vermilion")
        inkwells.give(taken)
        inkwells.lend(_.filled)
      . assert(!_)

    suite(m"Scribe tests"):
      test(m"`Array.scribe` fills through branded indices"):
        Array.scribe[Int](4) { scribe => extent => extent.each { i => scribe(i) = i.n0*2 } }
        . to[List]
      . assert(_ == List(0, 2, 4, 6))

      test(m"a scribe reads back what it wrote"):
        var last = -1

        Array.scribe[Int](3): scribe =>
          extent =>
            extent.each { i => scribe(i) = 7 }
            extent.each { i => last = scribe(i) }

        last
      . assert(_ == 7)

      test(m"`place` copies a whole frozen array, clamped to the space"):
        val source = Array(1, 2, 3, 4, 5)

        val target = Array.scribe[Int](4): scribe =>
          extent => extent.each { i => if i == Sec then scribe.place(source, i) }

        target.to[List]
      . assert(_ == List(0, 1, 2, 3))

      test(m"`append` writes sequentially and clamps at the end"):
        Array.scribe[Int](3): scribe =>
          _ =>
            scribe.append(5)
            scribe.append(6)
            scribe.append(7)
            scribe.append(8)
        . to[List]
      . assert(_ == List(5, 6, 7))

      test(m"`mark` counts appended elements"):
        var count = -1

        Array.scribe[Int](5): scribe =>
          _ =>
            scribe.append(1)
            scribe.append(2)
            count = scribe.mark

        count
      . assert(_ == 2)

      test(m"a surveyor skips whitespace and reports the run"):
        val line = t"   indent"
        var skipped = -1
        var next = ' '

        line.survey: surveyor =>
          skipped = (surveyor.pace(_ == ' '): Interval).size
          surveyor.point.let { i => next = line(i) }

        (skipped, next)
      . assert(_ == ((3, 'i')))

      test(m"a surveyor detects successive runs with their lengths"):
        val styles = Array(7L, 7L, 7L, 9L, 9L, 3L)
        var lengths: List[Int] = Nil

        styles.survey: surveyor =>
          while surveyor.more do
            surveyor.point.let: start =>
              val style = styles.at(start)
              lengths ::= (surveyor.pace(_ == style): Interval).size

        lengths.reverse
      . assert(_ == List(3, 2, 1))

      test(m"a negated `pace` stops at the delimiter, and `remainder` brands the rest"):
        val csv = t"key:value"
        var key = t""
        var rest = -1

        csv.survey: surveyor =>
          val name = surveyor.pace(_ != ':')
          val builder = java.lang.StringBuilder()
          csv.iterate(name) { i => builder.append(csv(i)) }
          key = String(builder).tt
          rest = (surveyor.remainder: Interval).size

        (key, rest)
      . assert(_ == ((t"key", 6)))

      test(m"`peek` tests the current element without advancing"):
        val text = t"-x"

        text.survey: surveyor =>
          val dash = surveyor.peek(_ == '-')
          val same = surveyor.peek(_ == '-')
          surveyor.advance()
          (dash, same, surveyor.peek(_ == '-'), surveyor.peek(_ == 'x'))
      . assert(_ == ((true, true, false, true)))

      test(m"`matches` compares a pattern without advancing"):
        val data = t"abcdef"

        data.survey: surveyor =>
          surveyor.advance()
          val hit = surveyor.matches(t"bcd") { (left, right) => left == right }
          val miss = surveyor.matches(t"bce") { (left, right) => left == right }
          val long = surveyor.matches(t"bcdefgh") { (left, right) => left == right }
          (hit, miss, long, surveyor.passed)
      . assert(_ == ((true, false, false, 1)))

      test(m"`glimpse` lends a branded lookahead window without advancing"):
        val text = t"hello"

        text.survey: surveyor =>
          val window = surveyor.glimpse(3).let { interval => (interval: Interval).size }
          val overrun = surveyor.glimpse(9)
          (window, overrun, surveyor.passed)
      . assert(_ == ((3, Unset, 0)))

      // A surveyor over a sub-interval begins at its start and is exhausted at its limit, so
      // a scan bounded by anything but the collection's own length cannot overrun it.
      test(m"a confined surveyor starts at its interval's start"):
        val text = t"abcdef"
        text.survey(text.extent.capped(4)) { surveyor => surveyor.passed }
      . assert(_ == 0)

      test(m"a confined surveyor is exhausted at its interval's limit"):
        val text = t"abcdef"
        val builder = java.lang.StringBuilder()

        text.survey(text.extent.capped(4)): surveyor =>
          while surveyor.more do surveyor.next(()) { char => builder.append(char) }

        String(builder).tt
      . assert(_ == t"abcd")

      test(m"a confined surveyor paces no further than its limit"):
        val text = t"aaaaaa"

        text.survey(text.extent.capped(4)): surveyor =>
          (surveyor.pace(_ == 'a'): Interval).size

      . assert(_ == 4)

      test(m"a confined surveyor reads from a later start"):
        val text = t"abcdef"
        val builder = java.lang.StringBuilder()

        text.survey(text.extent.beyond(2)): surveyor =>
          while surveyor.more do surveyor.next(()) { char => builder.append(char) }

        String(builder).tt
      . assert(_ == t"cdef")

      test(m"`next` consumes elements one at a time"):
        val text = t"ab"
        val builder = java.lang.StringBuilder()

        text.survey: surveyor =>
          while surveyor.more do surveyor.next(()) { char => builder.append(char) }
          surveyor.next(builder.append('!')) { char => builder.append(char) }

        String(builder).tt
      . assert(_ == t"ab!")

      test(m"`take` consumes a counted, clamped run"):
        val text = t"abcde"
        var sizes: List[Int] = Nil

        text.survey: surveyor =>
          sizes ::= (surveyor.take(2): Interval).size
          sizes ::= (surveyor.take(9): Interval).size

        sizes.reverse
      . assert(_ == List(2, 3))

      test(m"`triples` visits whole groups and returns the branded remainder"):
        val data = Array[Byte](1, 2, 3, 4, 5, 6, 7, 8)
        var sums: List[Int] = Nil
        var rest = -1

        val remainder = data.triples { (a, b, c) => sums ::= a + b + c }
        rest = (remainder: Interval).size

        (sums.reverse, rest)
      . assert(_ == ((List(6, 15), 2)))

      test(m"`pairs` and `quads` group evenly with empty remainders"):
        val data = Array[Byte](1, 2, 3, 4)
        var pairSum = 0
        var quadSum = 0

        val pairRest = data.pairs { (a, b) => pairSum += a + b }
        val quadRest = data.quads { (a, b, c, d) => quadSum += a + b + c + d }

        (pairSum, (pairRest: Interval).size, quadSum, (quadRest: Interval).size)
      . assert(_ == ((10, 0, 10, 0)))

      test(m"`adjacent` visits every overlapping pair"):
        val text = t"abcd"
        val builder = java.lang.StringBuilder()
        text.adjacent { (left, right) => builder.append(left).nn.append(right).nn.append('.') }
        String(builder).tt
      . assert(_ == t"ab.bc.cd.")

      test(m"a lattice mints whole rows within the storage"):
        // 10 elements, rows of 3 spaced 4 apart: rows at 0, 4 — a third row (start 8,
        // needing 8+3 <= 10) does not fit.
        val data = Array(0, 1, 2, 3, 4, 5, 6, 7, 8, 9)
        var rows: List[List[Int]] = Nil

        data.lattice(3, 4, 0): lattice =>
          lattice.rows: (y, row) =>
            var elements: List[Int] = Nil
            data.iterate(row) { i => elements ::= data.at(i) }
            rows ::= elements.reverse

        rows.reverse
      . assert(_ == List(List(0, 1, 2), List(4, 5, 6)))

      test(m"`point` linearizes in-range coordinates and rejects others"):
        val data = Array(0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11)

        data.lattice(3, 4, 0): lattice =>
          val hit = lattice.point(2, 1).let { i => data.at(i) }
          (hit, lattice.point(3, 1).absent, lattice.point(0, 3).absent, lattice.height)
      . assert(_ == ((6, true, true, 3)))

      test(m"a lattice with an offset addresses a sub-plane"):
        val data = Array(9, 9, 0, 1, 2, 3)
        var sum = 0

        data.lattice(2, 2, 2): lattice =>
          lattice.rows { (y, row) => data.iterate(row) { i => sum += data.at(i) } }
          sum += lattice.height*100

        sum
      . assert(_ == 206)

      test(m"an exhausted surveyor has no point and an empty remainder"):
        val text = t"ab"

        text.survey: surveyor =>
          surveyor.pace { _ => true }
          (surveyor.more, surveyor.point, (surveyor.remainder: Interval).size)
      . assert(_ == ((false, Unset, 0)))

      test(m"a scribe's extent scans what was written"):
        var kept = 0

        Array.scribe[Int](5): scribe =>
          extent =>
            extent.each { i => scribe(i) = i.n0 }
            extent.each { i => if scribe(i) <= 2 then kept += 1 }

        kept
      . assert(_ == 3)

    // test(m"Display a PID"):
    //   Pid(2999).toString
    // .assert(_ == "↯2999")

    suite(m"Mean tests"):
      test(m"Simple median"):
        Iterable[Double](7, 25, 1, 24, 2, 3, 23, 4, 22, 5, 21).mean
      . assert(_.lay(false)(_ === 12.454545 ± 0.00001))

      test(m"Simple median, different pivot"):
        Iterable[Double](25, 1, 24, 2, 3, 23, 4, 22, 5, 21, 7).mean
      . assert(_.lay(false)(_ === 12.454545 ± 0.00001))

      test(m"Simple median, even items"):
        Iterable[Double](25, 1, 24, 2, 3, 23, 4, 22, 5, 21, 7, 8).mean
      . assert(_.lay(false)(_ === 12.1 ± 0.1))

      test(m"Simple median, even items, different order"):
        Iterable[Double](8, 25, 1, 24, 2, 3, 23, 4, 22, 5, 21, 7).mean
      . assert(_.lay(false)(_ === 12.1 ± 0.1))

      test(m"Simple median, even items, different elements"):
        Iterable[Double](10, 125, -1, 124, -2, -3, 123, -4, 122, -5, 121, 9).mean
      . assert(_.lay(false)(_ === 51.6 ± 0.1))

      test(m"Mean of temperatures"):
        Iterable(Fahrenheit(10), Fahrenheit(10), Fahrenheit(40)).mean2
      . assert(_ == Fahrenheit(20))

      test(m"Mean of even number of temperatures"):
        Iterable(Celsius(40), Celsius(35), Celsius(45), Celsius(75)).mean2
      . assert(_ == Celsius(48.75))

      test(m"Mean of quantities"):
        Iterable(10*Metre/Second, 30*Metre/Second, 5*Metre/Second, 20*Metre/Second).mean
      . assert(_ == 16.25*Metre/Second)

    suite(m"bin tests"):
      test(m"Specify a byte"):
        val x: Byte = bin"10101010"
        x
      . assert(_ == -86)

      test(m"Specify a short"):
        val x: Short = bin"01111111 11111111"
        x
      . assert(_ == 32767)

      test(m"Specify an integer"):
        val x: Int = bin"00000000 11111111 11111111 11111111"
        x
      . assert(_ == 16777215)

      test(m"Specify a long"):
        val x: Long = bin"10101010 10101010 10101010 10101010 00000000 11111111 11111111 11111111"
        x
      . assert(_ == -6148914694083051521L)

      test(m"Too many bits"):
        demilitarize:
          val long: Long =
            bin"010101010 10101010 10101010 10101010 00000000 11111111 11111111 11111111"

          long
        .map(_.message)
      . assert(_ == List(t"↯/s.27.5 a binary literal must be 8, 16, 32 or 64 bits long"))

      test(m"Incorrect bit count"):
        demilitarize:
          val x: Long = bin"0101010 10101010 10101010 10101010 00000000 11111111 11111111 11111111"
          x
        .map(_.message)
      . assert(_ == List(t"↯/s.27.5 a binary literal must be 8, 16, 32 or 64 bits long"))

      test(m"Too many bits for type"):
        demilitarize:
          val x: Byte = bin"00011111 11111111"
          x
      . assert(!_.nil)

      test(m"Non-binary content"):
        demilitarize:
          bin"00011112 11111111"
        .map(_.message)
      . assert(_ == List(t"↯/s.27.2 a binary value can only contain characters '0' or '1'"))

    suite(m"hex tests"):
      test(m"Specify some bytes"):
        hex"bacdf1e9".to[List]
      . assert(_ == Data(-70, -51, -15, -23).to[List])

      test(m"Specify some bytes in uppercase with a space"):
        hex"BACD F1E9".to[List]
      . assert(_ == Data(-70, -51, -15, -23).to[List])

      test(m"Non-even number of bytes"):
        demilitarize:
          hex"bacdf1e"
        .map(_.message)
      . assert(_ == List(t"↯/s.27.3 a hexadecimal value must have an even number of digits"))

      test(m"Non-hex content"):
        demilitarize:
          hex"bacdf1eg"
        .map(_.message)
      . assert(_ == List(t"↯/s.27.4 g is not a valid hexadecimal character"))

      /*test(m"Convert a byte to hex"):
        126.toByte.hex
      . assert(_ == t"7e")

      test(m"Convert a short to hex"):
        32767.toShort.hex
      . assert(_ == t"7fff")

      test(m"Convert an integer to hex"):
        123456789.hex
      . assert(_ == t"75bcd15")

      test(m"Convert a long to hex"):
        654321123456789L.hex
      . assert(_ == t"2531a0221f715")*/

      // test(m"Pattern match hex"):
      //   t"1234" match
      //     case Hex(value) => value
      //     case _          => 0
      // .assert(_ == 4660)

    suite(m"Collections tests"):
      val numbers = List(t"one", t"two", t"four", t"six", t"eight", t"nine")

      // test(m"Index unique numbers by their first letter"):
      //   safely:
      //     numbers.indexBy(_.head)
      // .assert(_ == Map('o' -> t"one", 't' -> t"two", 'f' -> t"four", 's' -> t"six", 'e' -> t"eight", 'n' -> t"nine"))

      //test(m"Index unique numbers by their length"):
      //  capture[DuplicateIndexError]:
      //    numbers.indexBy(_.length)
      //.assert(_ == DuplicateIndexError())

      test(m"Sift some options"):
        List(None, Some(1), Some(2), None).sift[None.type]
      . assert(_ == List(None, None))

      test(m"Sift on singleton type"):
        List.range(0, 10).sift[5]
      . assert(_ == List(5))

      test(m"Sift on a union of singleton types"):
        List.range(0, 10).sift[5 | 7]
      . assert(_ == List(5, 7))

      test(m"Map a List to twins"):
        List(1, 2, 3).bi
      . assert(_ == List((1, 1), (2, 2), (3, 3)))

      test(m"Map a Set to triples"):
        Set(1, 2, 3).tri
      . assert(_ == Set((1, 1, 1), (2, 2, 2), (3, 3, 3)))

      test(m"Take a snapshot of an array"):
        val array = scala.Array[Int](1, 2, 3, 4, 5)
        array(1) = 17
        val snapshot: Array[Int]^{} = array.snapshot
        array(1) = 42
        snapshot.to[List]
      . assert(_ == List(1, 17, 3, 4, 5))

      test(m"Take Map#upsert as an insertion"):
        val map = Map(1 -> "one", 2 -> "two")
        map.upsert(3, _.or("three"))
      . assert(_ == Map(1 -> "one", 2 -> "two", 3 -> "three"))

      test(m"Take Map#upsert as an update"):
        val map = Map(1 -> "one", 2 -> "two")
        map.upsert(2, _.or("")+"!")
      . assert(_ == Map(1 -> "one", 2 -> "two!"))

      test(m"Collation"):
        val map1: Map[Int, List[String]] = Map(1 -> List("one"), 2 -> List("two"))
        val map2: Map[Int, List[String]] = Map(2 -> List("deux"), 3 -> List("trois"))
        map1.collate(map2): (left, right) =>
          left + right
      . assert(_ == (Map(1 -> List("one"), 2 -> List("two", "deux"), 3 -> List("trois"))
            : Map[Int, List[String]]))

      test(m"runs"):
        List(1, 2, 2, 1, 1, 1, 4, 4).runs
      . assert(_ == List(List(1), List(2, 2), List(1, 1, 1), List(4, 4)))

      test(m"runsBy"):
        List(1, 2, 2, 1, 1, 1, 4, 4).runsBy(_%3)
      . assert(_ == List(List(1), List(2, 2), List(1, 1, 1, 4, 4)))

    suite(m"Longest train tests"):
      test(m"Find longest train of zeros in middle"):
        List(1, 0, 0, 2, 3, 4, 0, 0, 0, 5, 6, 0, 7).longestTrain(_ == 0)
      . assert(_ == (6, 3))

      test(m"Find longest train of zeros at start"):
        List(0, 0, 0, 2, 3, 4, 0, 0, 1, 5, 6, 0, 7).longestTrain(_ == 0)
      . assert(_ == (0, 3))

      test(m"Find longest train of zeros at end"):
        List(0, 0, 1, 2, 3, 4, 0, 0, 1, 5, 6, 0, 0, 0, 0).longestTrain(_ == 0)
      . assert(_ == (11, 4))

    suite(m"Optional tests"):
      val absentInt: Optional[Int] = Unset
      val setInt: Optional[Int] = 42

      test(m"Check whether absent value is absent"):
        absentInt.absent
      . assert(_ == true)

      test(m"Check thet set value is not absent"):
        setInt.absent
      . assert(_ == false)

      test(m"Assume a set value is present"):
        val x: Int = unsafely(setInt.assume)
        x
      . assert(_ == 42)

      test(m"Provide an alternative for an absent value"):
        absentInt.or(1)
      . assert(_ == 1)

      test(m"Provide an alternative for a set value"):
        setInt.or(1)
      . assert(_ == 42)

      test(m"Presume a default value for an absent value"):
        absentInt.presume
      . assert(_ == 0)

      test(m"Convert an absent value to an Option"):
        absentInt.option
      . assert(_ == None)

      test(m"Convert a set value to an Option"):
        setInt.option
      . assert(_ == Some(42))

      test(m"Fold over a Optional"):
        absentInt.lay(0)(_ + 1)
      . assert(_ == 0)

      test(m"Fold over a set Optional"):
        setInt.lay(0)(_ + 1)
      . assert(_ == 43)

      test(m"Map over an absent Optional"):
        absentInt.let(_ + 1)
      . assert(_ == Unset)

      test(m"Map over a set Optional"):
        setInt.let(_ + 1)
      . assert(_ == 43)

      test(m"Construct a new Optional from a null value"):
        val x: String | Null = null
        Optional(x)
      . assert(_ == Unset)

      test(m"Construct a new Optional from a possibly-null value"):
        val x: String | Null = ""
        Optional(x)
      . assert(_ == "")

      test(m"Convert an option to an optional"):
        val x: Option[Int] = Some(42)
        x.optional
      . assert(_ == 42)

      test(m"Convert an empty Option to an optional"):
        val x: Option[Int] = None
        x.optional
      . assert(_ == Unset)

      // test(m"Presume a value for an empty Option"):
      //   val x: Option[List[Int]] = None
      //   x.presume
      // .assert(_ == Nil)

    suite(m"PID & exit status tests"):
      test(m"Zero exit-status is OK"):
        Exit(0)
      . assert(_ == Exit.Ok)

      test(m"Positive exit-status is a failure"):
        Exit(1)
      . assert(_ == Exit.Fail(1))

      test(m"Ok has exit status 0"):
        Exit.Ok
      . assert(_() == 0)

      test(m"Failure has non-zero exit status"):
        Exit.Fail(3)
      . assert(_() == 3)

    suite(m"Data tests"):
      test(m"Construct a `Data` literal"):
        Data(1, 2, 3)
      . assert(_.size == 3)

      // test(m"Construct a `Data` value from a Long"):
      //   Data(Long.MaxValue)
      // .assert(_.length == 8)

      test(m"Construct an empty `Data`"):
        Data()
      . assert(_.size == 0)

    suite(m"Memory tests"):
      test(m"Construct a simple Memory"):
        4.b: Memory
      . assert(_ == Memory(4))

      test(m"Divide one Memory by an integer"):
        1024.b/128
      . assert(_ == 8.b)

      test(m"Divide one `Memory` by another"):
        1024.b/128.b
      . assert(_.coincides(8.0))

      // test(m"Construct a simple Memory in kB"):
      //   4.kb: Memory
      // .assert(_ == Memory(4096))

      // test(m"Construct a simple Memory in MB"):
      //   4.mb: Memory
      // .assert(_ == Memory(4096*1024L))

      // test(m"Construct a simple Memory in GB"):
      //   4.gb: Memory
      // .assert(_ == Memory(4096*1024L*1024L))

      // test(m"Construct a simple Memory in TB"):
      //   4.tb: Memory
      // .assert(_ == Memory(4096*1024L*1024L*1024L))

      /*test(m"Compare bytes with >"):
        4.gb > 4.mb
      . assert(_ == true)

      test(m"Compare bytes with >="):
        4.gb >= 4.mb*1024
      . assert(_ == true)*/

      // test(m"Sort some byte sizes"):
      //   List(1.b, 1.mb, 1.kb).sorted
      // .assert(_ == List(1.b, 1.kb, 1.mb))

    // suite(m"Y-combinator test"):
    //   test(m"Check factorial implementation"):
    //     def factorial(n: Int): Int = fix[Int] { i => if i <= 0 then 1 else i*recur(i - 1) } (n)
    //     factorial(4)
    //   .assert(_ == 24)

    // While the collection aliases remain transparent, the stdlib member `to(Factory)` shadows
    // the kind-polymorphic `to` for collection receivers, so `Text` (no such member) is the
    // receiver these tests exercise; collection receivers activate as the aliases become opaque.
    suite(m"Convertible tests"):
      test(m"Text to List of chars"):
        "abc".tt.to[List]
      . assert(_ == List('a', 'b', 'c'))

      test(m"Text to Set of chars deduplicates"):
        "aba".tt.to[Set]
      . assert(_ == Set('a', 'b'))

      test(m"Text to Sequence of chars"):
        "abc".tt.to[Sequence]
      . assert(_ == Sequence('a', 'b', 'c'))

      test(m"Text to Text is the identity"):
        "abc".tt.to[Text]
      . assert(_ == "abc".tt)

      test(m"Result type of to[List] is inferred fully applied"):
        val list: List[Char] = "xy".tt.to[List]
        list.size
      . assert(_ == 2)

    suite(m"Vacuiscible tests"):
      test(m"non-empty Text is not nil"):
        "abc".tt.nil
      . assert(_ == false)

      test(m"empty Text is nil"):
        "".tt.nil
      . assert(_ == true)

    suite(m"confine tests"):
      test(m"confined Map key accesses bare value"):
        val map = Map(1 -> "one".tt, 2 -> "two".tt)
        map.confine(1).let(map(_))
      . assert(_ == "one".tt)

      test(m"absent Map key does not confine"):
        val map = Map(1 -> "one".tt)
        map.confine(9).let(map(_))
      . assert(_ == Unset)

    suite(m"pick tests"):
      test(m"pick applies the lambda to a confined key"):
        val map = Map(1 -> "one".tt, 2 -> "two".tt)
        map.pick(2) { key => map(key).upper }
      . assert(_ == "TWO".tt)

      test(m"pick is absent for an undefined key"):
        val map = Map(1 -> "one".tt)
        map.pick(9)(map(_))
      . assert(_ == Unset)

      test(m"pick reads a sequence bare at a checked ordinal"):
        val sequence = Sequence(10, 20, 30)
        sequence.pick(2.z) { ordinal => sequence(ordinal) + ordinal.n0 }
      . assert(_ == 32)

      test(m"pick is absent beyond a sequence's extent"):
        val sequence = Sequence(10, 20, 30)
        sequence.pick(3.z)(sequence(_))
      . assert(_ == Unset)

    suite(m"Scoped tests"):
      test(m"an unbound scoped value reads as Unset"):
        Scoped[Int]()()
      . assert(_ == Unset)

      test(m"a scoped value is readable inside its block"):
        val scoped = Scoped[Int]()
        scoped(7)(scoped())
      . assert(_ == 7)

      test(m"a block returns its result"):
        val scoped = Scoped[Text]()
        scoped(t"x")(t"result")
      . assert(_ == t"result")

      test(m"a scoped value is unbound again after its block"):
        val scoped = Scoped[Int]()
        scoped(7)(())
        scoped()
      . assert(_ == Unset)

      test(m"a nested block sees the innermost binding"):
        val scoped = Scoped[Int]()
        scoped(1)(scoped(2)(scoped()))
      . assert(_ == 2)

      test(m"the outer binding is restored after a nested block"):
        val scoped = Scoped[Int]()
        scoped(1):
          scoped(2)(())
          scoped()
      . assert(_ == 1)

      test(m"the previous binding is restored when the block throws"):
        val scoped = Scoped[Int]()
        scoped(1):
          try scoped(2)(throw Exception()) catch case _: Exception => ()
          scoped()
      . assert(_ == 1)

      test(m"a binding is not visible from another thread"):
        val scoped = Scoped[Int]()
        val seen: Atomic.Ref[Optional[Int]] = Atomic.Ref(Unset)
        scoped(7):
          val runnable: Runnable = () => seen() = scoped()
          val thread = Thread(runnable)
          thread.start()
          thread.join()
        seen()
      . assert(_ == Unset)

    suite(m"unused tests"):
      test(m"a free base name is returned as it is"):
        unused(t"name")(_ => false)
      . assert(_ == t"name")

      test(m"a taken base name gets the suffix 2"):
        unused(t"name")(_ == t"name")
      . assert(_ == t"name2")

      test(m"the suffix counts up past every taken name"):
        val taken = Set(t"name", t"name2", t"name3")
        unused(t"name")(taken.has(_))
      . assert(_ == t"name4")

      test(m"the suffix 1 is never proposed"):
        unused(t"name")(_ == t"name1")
      . assert(_ == t"name")

      test(m"candidates are tried in order"):
        var tried: List[Text] = Nil
        unused(t"name"): candidate =>
          tried ::= candidate
          candidate != t"name3"
        tried.reverse
      . assert(_ == List(t"name", t"name2", t"name3"))

    suite(m"Atomic tests"):
      test(m"a count reads back its initial value"):
        Atomic.Int(7)()
      . assert(_ == 7)

      test(m"a count is stored through assignment syntax"):
        val count = Atomic.Int(0)
        count() = 12
        count()
      . assert(_ == 12)

      test(m"swapping a count yields the displaced value"):
        val count = Atomic.Int(3)
        count.swap(9)
      . assert(_ == 3)

      test(m"a swapped count holds the new value"):
        val count = Atomic.Int(3)
        count.swap(9)
        count()
      . assert(_ == 9)

      test(m"replace succeeds when the expected value matches"):
        val count = Atomic.Int(1)
        count.replace(1, 2)
      . assert(_ == true)

      test(m"replace fails when the expected value differs"):
        val count = Atomic.Int(1)
        count.replace(5, 2)
      . assert(_ == false)

      test(m"a failed replace leaves the count untouched"):
        val count = Atomic.Int(1)
        count.replace(5, 2)
        count()
      . assert(_ == 1)

      test(m"a published count is readable"):
        val count = Atomic.Int(0)
        count.publish(4)
        count()
      . assert(_ == 4)

      test(m"a tally reads back its initial value"):
        Atomic.Long(9000000000L)()
      . assert(_ == 9000000000L)

      test(m"a flag defaults to false"):
        Atomic.Bool()()
      . assert(_ == false)

      test(m"a flag is stored through assignment syntax"):
        val flag = Atomic.Bool()
        flag() = true
        flag()
      . assert(_ == true)

      test(m"swapping a flag reports whether it was already raised"):
        val flag = Atomic.Bool()
        flag.swap(true)
      . assert(_ == false)

      test(m"a cell reads back its initial value"):
        Atomic.Ref(t"alpha")()
      . assert(_ == t"alpha")

      test(m"a cell is stored through assignment syntax"):
        val cell = Atomic.Ref(t"alpha")
        cell() = t"beta"
        cell()
      . assert(_ == t"beta")

      // The `.nn` this replaces would THROW here rather than yielding `Unset`, since `Unset` is
      // `null` at runtime. This test is the guarantee that a vacant cell reads as absent.
      test(m"a vacant cell reads as Unset"):
        Atomic.Ref.vacant[Text]()
      . assert(_ == Unset)

      test(m"a vacant cell holds a value once filled"):
        val cell = Atomic.Ref.vacant[Text]
        cell() = t"filled"
        cell()
      . assert(_ == t"filled")

      test(m"an emptied cell reads as Unset again"):
        val cell = Atomic.Ref.vacant[Text]
        cell() = t"filled"
        cell() = Unset
        cell()
      . assert(_ == Unset)

      test(m"cells read as Unset before they are written"):
        Atomic.Refs[Text](4)(Prim)
      . assert(_ == Unset)

      test(m"a cell slot is stored through assignment syntax"):
        val cells = Atomic.Refs[Text](4)
        cells(Prim) = t"first"
        cells(Prim)
      . assert(_ == t"first")

      test(m"cell slots are independent"):
        val cells = Atomic.Refs[Text](4)
        cells(Prim) = t"first"
        cells(Sec)
      . assert(_ == Unset)

      test(m"a published cell slot is readable"):
        val cells = Atomic.Refs[Text](4)
        cells.publish(Sec, t"second")
        cells(Sec)
      . assert(_ == t"second")

      test(m"cells report their size"):
        Atomic.Refs[Text](6).size
      . assert(_ == 6)

    suite(m"Atomic match-type resolution"):
      // Each of these is a *typed* declaration: it compiles only if `Atomic[x]` reduced to the
      // intended concrete type, since the extensions differ per type and the ascription is
      // checked. The assertions confirm the value behaves as that type at runtime too.
      test(m"Atomic[Int] is a count"):
        val count: Atomic[Int] = Atomic(41)
        count() = count() + 1
        count()
      . assert(_ == 42)

      test(m"Atomic[Long] is a tally"):
        val tally: Atomic[Long] = Atomic(9000000000L)
        tally()
      . assert(_ == 9000000000L)

      test(m"Atomic[Boolean] is a flag"):
        val flag: Atomic[Boolean] = Atomic(false)
        flag.swap(true)
      . assert(_ == false)

      test(m"Atomic of a reference type is a cell"):
        val cell: Atomic[Person] = Atomic(Person(t"Hamlet", 30))
        cell().name
      . assert(_ == t"Hamlet")

      // The risky reduction: `Optional[Text]` is the union `Unset | Text`, and the match type
      // must rule out the `Int`/`Long`/`Boolean` arms against a union scrutinee to reach `Cell`.
      test(m"Atomic of an Optional reduces to a cell"):
        val cell: Atomic[Optional[Text]] = Atomic(Unset)
        cell() = t"present"
        cell()
      . assert(_ == t"present")

      test(m"an Optional-typed atomic reads as Unset when vacant"):
        val cell: Atomic[Optional[Text]] = Atomic(Unset)
        cell()
      . assert(_ == Unset)

      // Confirms the primitive `apply` overload wins over the generic one: were the generic
      // chosen, this would be a `Cell[Int]` and `Atomic.Int`'s extension would not apply.
      test(m"Atomic(0) selects the unboxed count, not a boxed cell"):
        val count: Atomic.Int = Atomic(0)
        count.swap(5)
      . assert(_ == 0)

      test(m"Atomic(true) selects the unboxed flag"):
        val flag: Atomic.Bool = Atomic(true)
        flag()
      . assert(_ == true)

    suite(m"Atomic transitions"):
      test(m"since yields the value installed"):
        val count = Atomic.Int(7)
        count.since(_ + 1)
      . assert(_ == 8)

      test(m"ere yields the value displaced"):
        val count = Atomic.Int(7)
        count.ere(_ + 1)
      . assert(_ == 7)

      test(m"a transition is applied to the cell"):
        val count = Atomic.Int(7)
        count.ere(_ + 1)
        count()
      . assert(_ == 8)

      test(m"since adds a non-literal step"):
        val count = Atomic.Int(10)
        val step = 5
        count.since(_ + step)
      . assert(_ == 15)

      test(m"ere claims a strided value"):
        val count = Atomic.Int(100)
        count.ere(_ + 2)
      . assert(_ == 100)

      test(m"a strided claim advances the count"):
        val count = Atomic.Int(100)
        count.ere(_ + 2)
        count()
      . assert(_ == 102)

      test(m"subtraction decrements"):
        val count = Atomic.Int(7)
        count.since(_ - 1)
      . assert(_ == 6)

      test(m"subtraction of a step"):
        val count = Atomic.Int(20)
        count.since(_ - 6)
      . assert(_ == 14)

      test(m"a constant transition installs it"):
        val count = Atomic.Int(3)
        count.since(_ => 99)
      . assert(_ == 99)

      test(m"a constant transition displaces the old value"):
        val count = Atomic.Int(3)
        count.ere(_ => 99)
      . assert(_ == 3)

      test(m"the identity transition reads"):
        val count = Atomic.Int(42)
        count.since(x => x)
      . assert(_ == 42)

      // No intrinsic exists for multiplication, so this goes through the retry loop; the answer
      // must still obey the ere/since contract.
      test(m"a general transition installs its result"):
        val count = Atomic.Int(6)
        count.since(_*3)
      . assert(_ == 18)

      test(m"a general transition displaces the old value"):
        val count = Atomic.Int(6)
        count.ere(_*3)
      . assert(_ == 6)

      test(m"a general transition is written through"):
        val count = Atomic.Int(6)
        count.ere(_*3)
        count()
      . assert(_ == 18)

      // A transition that declines by returning its argument must write nothing and report the
      // unchanged value, whichever end is asked for.
      test(m"a declining transition reports the unchanged value"):
        val count = Atomic.Int(5)
        count.since(current => if current > 100 then 0 else current)
      . assert(_ == 5)

      test(m"a declining transition leaves the count alone"):
        val count = Atomic.Int(5)
        count.ere(current => if current > 100 then 0 else current)
        count()
      . assert(_ == 5)

    suite(m"Atomic transitions on the other cells"):
      test(m"a tally increments"):
        val tally = Atomic.Long(9000000000L)
        tally.since(_ + 1L)
      . assert(_ == 9000000001L)

      test(m"a tally claims a strided value"):
        val tally = Atomic.Long(100L)
        tally.ere(_ + 8L)
      . assert(_ == 100L)

      test(m"a strided tally claim advances it"):
        val tally = Atomic.Long(100L)
        tally.ere(_ + 8L)
        tally()
      . assert(_ == 108L)

      test(m"a tally increments by an integer literal"):
        val tally = Atomic.Long(9000000000L)
        tally.since(_ + 1)
      . assert(_ == 9000000001L)

      test(m"a tally decrements by an integer literal"):
        val tally = Atomic.Long(9000000000L)
        tally.since(_ - 1)
      . assert(_ == 8999999999L)

      test(m"a tally advances by an integer which is not a literal"):
        val tally = Atomic.Long(100L)
        val stride: Int = 8
        tally.ere(_ + stride)
        tally()
      . assert(_ == 108L)

      test(m"a count advances by a character"):
        val count = Atomic.Int(1)
        count.since(_ + 'a')
      . assert(_ == 98)

      test(m"a general tally transition works"):
        val tally = Atomic.Long(6L)
        tally.since(_*3L)
      . assert(_ == 18L)

      // The one-shot idiom: `false` means this call is the one that raised the flag.
      test(m"raising an unset flag reports that this call won"):
        val flag = Atomic.Bool()
        flag.ere(_ => true)
      . assert(_ == false)

      test(m"raising an already-raised flag reports that it lost"):
        val flag = Atomic.Bool(true)
        flag.ere(_ => true)
      . assert(_ == true)

      test(m"raising a flag sets it"):
        val flag = Atomic.Bool()
        flag.ere(_ => true)
        flag()
      . assert(_ == true)

      test(m"a flag negates through the retry loop"):
        val flag = Atomic.Bool(false)
        flag.since(x => !x)
      . assert(_ == true)

      test(m"a cell transition installs the new value"):
        val cell = Atomic.Ref(t"alpha")
        cell.since(_ => t"beta")
      . assert(_ == t"beta")

      test(m"a cell transition displaces the old value"):
        val cell = Atomic.Ref(t"alpha")
        cell.ere(_ => t"beta")
      . assert(_ == t"alpha")

      test(m"a cell transition may call a method on the value"):
        val cell = Atomic.Ref(t"ALPHA")
        cell.since(_.lower)
      . assert(_ == t"alpha")

      test(m"a cell transition may construct from the value"):
        val cell = Atomic.Ref(Person(t"Hamlet", 30))
        cell.since(p => Person(p.name, p.age + 1)).age
      . assert(_ == 31)

      // The pattern-bound `n` is derived from the transitioned value, so calling a method on it
      // is admitted where applying a free function to the value would not be.
      test(m"a cell transition may match and rebuild"):
        val cell = Atomic.Ref[Optional[Int]](Unset)
        cell.since:
          case Unset  => 1
          case n: Int => n + 1
      . assert(_ == 1)

      test(m"a matched cell transition rebuilds from a present value"):
        val cell = Atomic.Ref[Optional[Int]](7)
        cell.since:
          case Unset  => 1
          case n: Int => n + 1
      . assert(_ == 8)

      test(m"revise applies an uninspectable transition"):
        val cell = Atomic.Ref(10)
        val combine: Int => Int = _*4
        cell.revise(combine)
      . assert(_ == 40)

      test(m"revise writes its result through"):
        val cell = Atomic.Ref(10)
        val combine: Int => Int = _*4
        cell.revise(combine)
        cell()
      . assert(_ == 40)

    suite(m"Atomic value-setting overload"):
      test(m"setting a count displaces the old value"):
        val count = Atomic.Int(3)
        count.ere(9)
      . assert(_ == 3)

      test(m"setting a count installs the new value"):
        val count = Atomic.Int(3)
        count.ere(9)
        count()
      . assert(_ == 9)

      test(m"setting a tally displaces the old value"):
        val tally = Atomic.Long(3L)
        tally.ere(9L)
      . assert(_ == 3L)

      // The one-shot idiom at its shortest.
      test(m"raising an unset flag reports that this call won it"):
        val flag = Atomic.Bool()
        flag.ere(true)
      . assert(_ == false)

      test(m"raising an already-raised flag reports that it lost"):
        val flag = Atomic.Bool(true)
        flag.ere(true)
      . assert(_ == true)

      test(m"setting a cell displaces the old value"):
        val cell = Atomic.Ref(t"alpha")
        cell.ere(t"beta")
      . assert(_ == t"alpha")

      test(m"the transition overload still resolves alongside it"):
        val count = Atomic.Int(3)
        count.ere(_ + 1)
      . assert(_ == 3)

      // A function-typed cell cannot use the value overload at all — `ere` commits to the
      // transition overload — so assignment is the spelling, and it works.
      test(m"a function-typed cell is set by assignment"):
        val cell = Atomic.Ref[Int => Int](_ + 1)
        val replacement: Int => Int = _*2
        cell() = replacement
        cell()(10)
      . assert(_ == 20)

    suite(m"Atomic primitive arrays"):
      // A fresh primitive array holds real zeros, so a slot reads as a value and not as an
      // absence — the honest difference from `Refs`, whose fresh slots are null.
      test(m"an int array reads zero before it is written"):
        Atomic.Ints(4)(Prim)
      . assert(_ == 0)

      test(m"an int slot is stored through assignment syntax"):
        val ints = Atomic.Ints(4)
        ints(Prim) = 12
        ints(Prim)
      . assert(_ == 12)

      test(m"int slots are independent"):
        val ints = Atomic.Ints(4)
        ints(Prim) = 12
        ints(Sec)
      . assert(_ == 0)

      test(m"a published int slot is readable"):
        val ints = Atomic.Ints(4)
        ints.publish(Sec, 7)
        ints(Sec)
      . assert(_ == 7)

      test(m"swapping an int slot yields the displaced value"):
        val ints = Atomic.Ints(4)
        ints(Prim) = 3
        ints.swap(Prim, 9)
      . assert(_ == 3)

      test(m"replacing an int slot succeeds on a match"):
        val ints = Atomic.Ints(4)
        ints.replace(Prim, 0, 5)
      . assert(_ == true)

      test(m"an int array reports its size"):
        Atomic.Ints(6).size
      . assert(_ == 6)

      test(m"a long array reads zero before it is written"):
        Atomic.Longs(4)(Prim)
      . assert(_ == 0L)

      test(m"a long slot is stored through assignment syntax"):
        val longs = Atomic.Longs(4)
        longs(Prim) = 9000000000L
        longs(Prim)
      . assert(_ == 9000000000L)

      test(m"a long array reports its size"):
        Atomic.Longs(3).size
      . assert(_ == 3)

    // `doc/philosophy/zero-cost.md` says the claim is tested rather than asserted, and this is
    // that test for `Atomic`. Each probe below is read back out of the classfile and checked for
    // the JDK instruction it should have become — so a dropped `inline`, a transition shape that
    // stops being recognised, or a release store quietly promoted to a volatile one all fail
    // here rather than silently costing something at every call site.
    suite(m"Atomic bytecode shape"):
      import classloaders.threadContextClassloader

      def methodBytecode(method: Text)(using Classloader): Optional[Bytecode] =
        safely:
          Classfile[AtomicProbes.type].let(_.methods.seek(_.name == method)).let(_.bytecode)

      // The JDK atomic method a probe compiled down to, if it reached exactly one.
      def atomicCalls(bytecode: Bytecode): Set[Text] =
        bytecode.instructions.map(_.opcode).sweep:
          case Bytecode.Opcode.Invokevirtual(owner, name, _)
          if owner.s.startsWith("java.util.concurrent.atomic") =>
            name
        . to[Set]

      def calls(method: Text, expected: Text)(using Classloader): Boolean =
        methodBytecode(method).lay(false)(atomicCalls(_).has(expected))

      // Any surviving dispatch to the wrapper's own vocabulary would mean an extension had not
      // inlined, and every operation would pay a call it should not.
      def callsWrapper(bytecode: Bytecode): Boolean =
        val names = Set(t"ere", t"since", t"revise", t"publish", t"swap", t"replace", t"update")

        bytecode.instructions.exists: instruction =>
          instruction.opcode match
            case Bytecode.Opcode.Invokevirtual(_, name, _)      => names.has(name)
            case Bytecode.Opcode.Invokeinterface(_, name, _, _) => names.has(name)
            case _                                              => false

      def hasBoxing(bytecode: Bytecode): Boolean =
        bytecode.instructions.exists: instruction =>
          instruction.opcode match
            case Bytecode.Opcode.Invokestatic(owner, method, _) =>
              owner.s.contains("BoxesRunTime") && method.s.contains("box")

            case _ =>
              false

      // A closure allocated per retry is exactly what the four hand-hoisted `UnaryOperator`
      // values in `parasite.Promise` existed to avoid; the transition must beta-reduce instead.
      def allocatesClosure(bytecode: Bytecode): Boolean =
        bytecode.instructions.exists: instruction =>
          instruction.opcode match
            case Bytecode.Opcode.Invokeinterface(owner, t"apply", _, _) =>
              owner.s.startsWith("scala.Function")

            case _ =>
              false

      test(m"since(_ + 1) becomes incrementAndGet"):
        calls(t"intSince", t"incrementAndGet")
      . assert(_ == true)

      test(m"ere(_ + 1) becomes getAndIncrement"):
        calls(t"intEre", t"getAndIncrement")
      . assert(_ == true)

      test(m"since(_ + n) becomes addAndGet"):
        calls(t"intAdd", t"addAndGet")
      . assert(_ == true)

      test(m"ere(_ + n) becomes getAndAdd"):
        calls(t"intClaim", t"getAndAdd")
      . assert(_ == true)

      test(m"since(_ - 1) becomes decrementAndGet"):
        calls(t"intDecrement", t"decrementAndGet")
      . assert(_ == true)

      test(m"ere(value) becomes getAndSet"):
        calls(t"intSet", t"getAndSet")
      . assert(_ == true)

      test(m"a long transition reaches AtomicLong's intrinsic"):
        calls(t"longSince", t"incrementAndGet")
      . assert(_ == true)

      test(m"raising a flag becomes getAndSet"):
        calls(t"boolRaise", t"getAndSet")
      . assert(_ == true)

      test(m"a read becomes get"):
        calls(t"intRead", t"get")
      . assert(_ == true)

      // The release store must stay a release store: promoting it to `set` would silently
      // strengthen the ordering that zephyrine's single-producer rings depend on.
      test(m"publish on an int array becomes lazySet, not set"):
        calls(t"intsPublish", t"lazySet")
      . assert(_ == true)

      test(m"publish on an int array does not become set"):
        calls(t"intsPublish", t"set")
      . assert(_ == false)

      test(m"publish on a long array becomes lazySet"):
        calls(t"longsPublish", t"lazySet")
      . assert(_ == true)

      test(m"an intrinsic transition leaves no dispatch to the wrapper"):
        methodBytecode(t"intSince").lay(true)(callsWrapper)
      . assert(_ == false)

      test(m"a general transition leaves no dispatch to the wrapper"):
        methodBytecode(t"intGeneral").lay(true)(callsWrapper)
      . assert(_ == false)

      test(m"a general transition compiles to a compare-and-set loop"):
        calls(t"intGeneral", t"compareAndSet")
      . assert(_ == true)

      test(m"a general transition allocates no closure"):
        methodBytecode(t"intGeneral").lay(true)(allocatesClosure)
      . assert(_ == false)

      test(m"an unboxed transition does not box"):
        methodBytecode(t"intGeneral").lay(true)(hasBoxing)
      . assert(_ == false)

      test(m"a reference read does not call nnFail"):
        methodBytecode(t"refRead").lay(true): bytecode =>
          bytecode.instructions.exists: instruction =>
            instruction.opcode match
              case Bytecode.Opcode.Invokestatic(_, t"nnFail", _) => true
              case _                                             => false

      . assert(_ == false)

    suite(m"Loop tests"):
      test(m"a loop running on one thread is stopped from another"):
        val watch: Loop^{} = loop(())
        val runnable: Runnable = () => watch.run()
        val thread: Thread = Thread(runnable).tap(_.setDaemon(true)).tap(_.start())
        Thread.sleep(500) // long enough for the running loop to have been compiled
        watch.stop()
        thread.join(5000)
        thread.isAlive
      . assert(_ == false)

      test(m"a loop which was stopped before it ran does not iterate"):
        val count: Atomic[Int] = Atomic(0)
        val watch: Loop^{} = loop(count.since(_ + 1))
        watch.stop()
        watch.run()
        count()
      . assert(_ == 0)

    suite(m"erased value tests"):
      test(m"an erased value satisfies an erased parameter"):
        def belmont(using erased casket: Casket): Text = t"Belmont"
        belmont(using !!)
      . assert(_ == t"Belmont")

      test(m"an erased value which would be read does not compile"):
        demilitarize:
          def venice(using casket: Casket): Text = Universal.toString(casket).tt
          venice(using !!)
        . map(error => Universal.toString(error.message).contains("is in fact used"))
      . assert(_ == List(true))

      test(m"the subtypes of a tuple are not a value to be read"):
        demilitarize:
          import rudiments.subtypes
          val suitors = (t"Morocco", 2, t"Arragon").subtypes[Text]
          suitors
        . map(error => Universal.toString(error.message).contains("is in fact used"))
      . assert(_.has(true))

    suite(m"Array.collect tests"):
      test(m"an unsized scribe yields only what was written"):
        Array.collect[Int](): scribe =>
          scribe.append(1)
          scribe.append(2)
          scribe.append(3)

        . length
      . assert(_ == 3)

      // The point of the type: appending past the hint grows rather than clamping, which is
      // what `Array.scribe`'s fixed lender does and why `ByteArrayOutputStream` was reached for.
      test(m"an unsized scribe grows past its hint"):
        Array.collect[Int](2): scribe =>
          var i = 0

          while i < 100 do
            scribe.append(i)
            i += 1

        . length
      . assert(_ == 100)

      test(m"a grown scribe keeps every element in order"):
        val grown = Array.collect[Int](2): scribe =>
          var i = 0

          while i < 100 do
            scribe.append(i*2)
            i += 1

        grown.at(Ordinal.zerary(99))
      . assert(_ == 198)

      test(m"an unsized scribe with no writes is empty"):
        Array.collect[Int]()(scribe => ()).length
      . assert(_ == 0)

      // The scribe is lent as a capability, so that it cannot be kept to write to the array
      // `collect` returns as frozen (#2891).
      test(m"collect's scribe cannot be kept beyond its block"):
        demilitarize:
          var kept: Optional[Scribe[Int]] = Unset
          Array.collect[Int]() { scribe => kept = scribe }
        . map(_.message)
      . assert(!_.nil)

      test(m"collect's scribe is written within its block"):
        demilitarize:
          Array.collect[Int]() { scribe => scribe.append(1) }
        . map(_.message)
      . assert(_ == Nil)

      // The fixed lender must be unaffected: it still returns an array of exactly the size
      // asked for, and its append still clamps rather than growing.
      test(m"the sized lender still returns exactly its size"):
        Array.scribe[Int](5): scribe =>
          extent => scribe.append(1)

        . length
      . assert(_ == 5)


object AtomicProbes:
  def intSince(a: Atomic[Int]): Int = a.since(_ + 1)
  def intEre(a: Atomic[Int]): Int = a.ere(_ + 1)
  def intAdd(a: Atomic[Int], n: Int): Int = a.since(_ + n)
  def intClaim(a: Atomic[Int], n: Int): Int = a.ere(_ + n)
  def intDecrement(a: Atomic[Int]): Int = a.since(_ - 1)
  def intSet(a: Atomic[Int]): Int = a.ere(5)
  def intRead(a: Atomic[Int]): Int = a()
  def intGeneral(a: Atomic[Int]): Int = a.since(_*3)
  def longSince(a: Atomic[Long]): Long = a.since(_ + 1L)
  def boolRaise(a: Atomic[Boolean]): Boolean = a.ere(true)
  def refRead(a: Atomic[Text]): Text = a()
  def intsPublish(a: Atomic.Ints, index: Ordinal, value: Int): Unit = a.publish(index, value)
  def longsPublish(a: Atomic.Longs, index: Ordinal, value: Long): Unit = a.publish(index, value)
