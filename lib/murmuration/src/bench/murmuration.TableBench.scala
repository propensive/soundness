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
┃   ╰───────╯╰─────────╯╰─────────╯╰───╯ ╰───╯╰────╌╰───╯╰───╯ ╰───╯╰────────╯╰───────╯╰───────╯   ┃
┃                                                                                                  ┃
┃    Soundness, version 0.54.0.                                                                    ┃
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

import java.util as ju
import java.util.concurrent as juc

import scala.collection.concurrent as scc
import scala.collection.immutable as sci
import scala.collection.mutable as scm

import anticipation.*
import denominative.*
import proscenium.*
import rudiments.*
import vacuous.*

import proscenium.dysasymptotics.linearEdit // the single edit is what is measured

// What a `Map`, a `Set` and a `Ledger` cost as the tables they are, beside the collections a
// program would otherwise use: the standard library's persistent `HashMap`, its mutable
// `HashMap`, and the JDK's. Every operation is written for each rival as its own users would
// write it, and for each of three kinds of key: an `Int`, which a `Map` keeps unboxed; a
// `Text`; and a small record whose equality is derived.
//
// A cell is one call of `map`, `set`, `ledger` or `shared` below. A lookup cell makes
// `probeCount` lookups; every other cell does its operation once, on a collection of `size`
// entries. `Several` is the accumulator shape — `size` edits, each on the map the last one
// gave — which copies a table every time, and so is quadratic where the persistent tree is
// not.
object TableBench:
  case class Station(line: Int, name: Text) derives Discernible

  enum Rival:
    case Soundness, Immutable, Mutable, Java

  enum Making:
    case SoundnessFrom, SoundnessBuild, ImmutableFrom, ImmutableBuilder, MutablePut, JavaPut

  enum Ordered:
    case Ledger, VectorMap, LinkedHashMap

  enum Cell:
    case SharedRegistry, ConcurrentHashMap, TrieMap

  enum Operation:
    case From, Build, Hit, Miss, Iterate, Edit, Several, Equal

  // The contenders for a read of a map made all at once: the map `Map.build` gives, the same
  // map rebuilt by `optimize` around a perfect hash of its keys, and the JDK's table.
  enum Read:
    case Built, Optimized, Java

  val probeCount: Int = 1024

  final class Fixture[key]
    ( val keys:    scala.Array[key],
      val hits:    scala.Array[key],
      val misses:  scala.Array[key],
      val extra:   key,
      val map:     Map[key, Int],
      val twin:    Map[key, Int],
      val set:     Set[key],
      val pair:    Set[key],
      val ledger:  Ledger[key, Int] ):

    val size: Int = keys.length
    val pairs: scala.List[(key, Int)] = scala.List.tabulate(size) { index => (keys(index), index) }
    val elements: scala.List[key] = scala.List.tabulate(size)(keys(_))

    val immutable: sci.HashMap[key, Int] = sci.HashMap.from(pairs)
    val immutableTwin: sci.HashMap[key, Int] = sci.HashMap.from(pairs.reverse)
    val mutable: scm.HashMap[key, Int] = scm.HashMap.from(pairs)
    val mutableTwin: scm.HashMap[key, Int] = scm.HashMap.from(pairs.reverse)
    val java: ju.HashMap[key, Int] = javaMap(pairs)
    val javaTwin: ju.HashMap[key, Int] = javaMap(pairs.reverse)

    val immutableSet: sci.HashSet[key] = sci.HashSet.from(elements)
    val immutablePair: sci.HashSet[key] = sci.HashSet.from(elements.reverse)
    val mutableSet: scm.HashSet[key] = scm.HashSet.from(elements)
    val mutablePair: scm.HashSet[key] = scm.HashSet.from(elements.reverse)
    val javaSet: ju.HashSet[key] = javaSetOf(elements)
    val javaPair: ju.HashSet[key] = javaSetOf(elements.reverse)

    val vector: sci.VectorMap[key, Int] = sci.VectorMap.from(pairs)
    val linked: scm.LinkedHashMap[key, Int] = scm.LinkedHashMap.from(pairs)

    // Lazy, so that only the rows which read it pay for the compiler.
    lazy val optimized: Map[key, Int] = map.optimize

    val concurrent: juc.ConcurrentHashMap[key, Int] = new juc.ConcurrentHashMap[key, Int](java)
    val trie: scc.TrieMap[key, Int] = scc.TrieMap.from(pairs)

    private def javaMap(pairs: scala.List[(key, Int)]): ju.HashMap[key, Int] =
      val table = new ju.HashMap[key, Int]()
      pairs.foreach { pair => table.put(pair._1, pair._2) }
      table

    private def javaSetOf(elements: scala.List[key]): ju.HashSet[key] =
      val table = new ju.HashSet[key]()
      elements.foreach(table.add(_))
      table

  // A fixture for one kind of key, made where the kind is known, so that the tables in it are
  // the ones a program which names the key type would be given.
  // The instance and the shapes are parameters, found where the key type is known: found in
  // here, for a key which is only a type parameter, they would be the universal ones.
  inline def fixture[key: scala.reflect.ClassTag](size: Int, inline key: Int => key)
    ( using key is Discernible, Map.Shape[key, Int], Map.Shape[key, Any] )
  :   Fixture[key] =

    val keys = scala.Array.tabulate[key](size) { index => key(index*7919 + 13) }

    val hits =
      if size == 0 then new scala.Array[key](0)
      else scala.Array.tabulate[key](probeCount): index =>
        key(((index*2654435761L)%size).toInt*7919 + 13)

    val misses = scala.Array.tabulate[key](probeCount) { index => key(-(index*7919 + 13)) }

    def table(reversed: Boolean): Map[key, Int] = Map.build[key, Int]: map =>
      var index = 0

      while index < size do
        val at = if reversed then size - 1 - index else index
        map(keys(at)) = at
        index += 1

    def group(reversed: Boolean): Set[key] = Set.build[key]: set =>
      var index = 0

      while index < size do
        set.add(keys(if reversed then size - 1 - index else index))
        index += 1

    val ledger = Ledger.build[key, Int]: ledger =>
      var index = 0

      while index < size do
        ledger(keys(index)) = index
        index += 1

    new Fixture[key]
      ( keys, hits, misses, key(-1), table(false), table(true), group(false), group(true),
        ledger )

  private val ints: ju.HashMap[Int, Fixture[Int]] = new ju.HashMap()
  private val texts: ju.HashMap[Int, Fixture[Text]] = new ju.HashMap()
  private val stations: ju.HashMap[Int, Fixture[Station]] = new ju.HashMap()
  private val cells: ju.HashMap[Int, Registry.Shared[Int, Int]] = new ju.HashMap()

  def intFixture(size: Int): Fixture[Int] =
    val found = ints.get(size)

    if found != null then found else
      val made = fixture[Int](size, index => index)
      ints.put(size, made)
      made

  def textFixture(size: Int): Fixture[Text] =
    val found = texts.get(size)

    if found != null then found else
      val made = fixture[Text](size, index => s"field-$index".tt)
      texts.put(size, made)
      made

  def stationFixture(size: Int): Fixture[Station] =
    val found = stations.get(size)

    if found != null then found else
      val made = fixture[Station](size, index => Station(index, s"stop-${index&15}".tt))
      stations.put(size, made)
      made

  def sharedCell(size: Int): Registry.Shared[Int, Int] =
    val found = cells.get(size)

    if found != null then found else
      val made = Registry.Shared[Int, Int]()
      val keys = intFixture(size).keys
      var index = 0

      while index < keys.length do
        val key = keys(index)
        val value = index
        made(_(key) = value)
        index += 1

      cells.put(size, made)
      made

  // ─── maps ─────────────────────────────────────────────────────────────────────────────────

  inline def mapOf[key](data: Fixture[key], operation: Int, rival: Int)
    ( using key is Discernible, Map.Shape[key, Int], Map.Shape[key, Any] )
  :   Any =

    val probes = if operation == 3 then data.misses else data.hits

    rival match
      case 0 => operation match
        case 0 => Map.from(data.pairs)

        case 1 =>
          val keys = data.keys

          Map.build[key, Int]: map =>
            var index = 0

            while index < keys.length do
              map(keys(index)) = index
              index += 1

        case 2 | 3 =>
          val map = data.map
          var found = 0
          var index = 0

          while index < probes.length do
            if map.at(probes(index)).present then found += 1
            index += 1

          found

        case 4 => data.map.fold(0) { (sum, entry) => sum + entry._2 }
        case 5 => data.map.define(data.extra, -1)

        case 6 =>
          val keys = data.keys
          var map: Map[key, Int] = Map[key, Int]()
          var index = 0

          while index < keys.length do
            map = map.define(keys(index), index)
            index += 1

          map

        case _ =>
          val discernible = scala.compiletime.summonInline[Map[key, Int] is Discernible]
          discernible.equal(data.map, data.twin)

      case 1 => operation match
        case 0 => sci.HashMap.from(data.pairs)

        case 1 =>
          val keys = data.keys
          val builder = sci.HashMap.newBuilder[key, Int]
          var index = 0

          while index < keys.length do
            builder.addOne((keys(index), index))
            index += 1

          builder.result()

        case 2 | 3 =>
          val map = data.immutable
          var found = 0
          var index = 0

          while index < probes.length do
            if map.contains(probes(index)) then found += 1
            index += 1

          found

        case 4 => data.immutable.foldLeft(0) { (sum, entry) => sum + entry._2 }
        case 5 => data.immutable.updated(data.extra, -1)

        case 6 =>
          val keys = data.keys
          var map: sci.HashMap[key, Int] = sci.HashMap.empty[key, Int]
          var index = 0

          while index < keys.length do
            map = map.updated(keys(index), index)
            index += 1

          map

        case _ => data.immutable == data.immutableTwin

      case 2 => operation match
        case 0 => scm.HashMap.from(data.pairs)

        case 1 | 6 =>
          val keys = data.keys
          val map = scm.HashMap.empty[key, Int]
          var index = 0

          while index < keys.length do
            map(keys(index)) = index
            index += 1

          map

        case 2 | 3 =>
          val map = data.mutable
          var found = 0
          var index = 0

          while index < probes.length do
            if map.contains(probes(index)) then found += 1
            index += 1

          found

        case 4 => data.mutable.foldLeft(0) { (sum, entry) => sum + entry._2 }
        case 5 => data.mutable.clone().addOne((data.extra, -1))
        case _ => data.mutable == data.mutableTwin

      case _ => operation match
        case 0 | 1 | 6 =>
          val keys = data.keys
          val map = new ju.HashMap[key, Int]()
          var index = 0

          while index < keys.length do
            map.put(keys(index), index)
            index += 1

          map

        case 2 | 3 =>
          val map = data.java
          var found = 0
          var index = 0

          while index < probes.length do
            if map.containsKey(probes(index)) then found += 1
            index += 1

          found

        case 4 =>
          val iterator = data.java.entrySet.nn.iterator.nn
          var sum = 0

          while iterator.hasNext do
            val value: Int = iterator.next().nn.getValue.nn
            sum += value

          sum

        case 5 =>
          val map = new ju.HashMap[key, Int](data.java)
          map.put(data.extra, -1)
          map

        case _ => data.java.equals(data.javaTwin)

  def map(kind: Int, operation: Int, rival: Int, size: Int): Any = kind match
    case 0 => mapOf[Int](intFixture(size), operation, rival)
    case 1 => mapOf[Text](textFixture(size), operation, rival)
    case _ => mapOf[Station](stationFixture(size), operation, rival)

  // `probeCount` reads of a map made all at once, by `read`, an ordinal of `Read`, counting those
  // found. Inlined, so that each kind of key and each way of reading has a call site of its own:
  // a site shared by a built map and an optimized one, or by optimized maps of different keys,
  // sees more than one class, and the JIT cannot then inline a perfect map's generated hash.
  inline def readOf[key](data: Fixture[key], hit: Boolean, inline read: Int): Int =
    val probes = if hit then data.hits else data.misses
    var found = 0
    var index = 0

    if read == 2 then
      val map = data.java

      while index < probes.length do
        if map.containsKey(probes(index)) then found += 1
        index += 1

    else
      val map = if read == 0 then data.map else data.optimized

      while index < probes.length do
        if map.at(probes(index)).present then found += 1
        index += 1

    found

  def read(kind: Int, hit: Boolean, read: Int, size: Int): Int = (kind, read) match
    case (0, 0) => readOf[Int](intFixture(size), hit, 0)
    case (0, 1) => readOf[Int](intFixture(size), hit, 1)
    case (0, _) => readOf[Int](intFixture(size), hit, 2)
    case (1, 0) => readOf[Text](textFixture(size), hit, 0)
    case (1, 1) => readOf[Text](textFixture(size), hit, 1)
    case (1, _) => readOf[Text](textFixture(size), hit, 2)
    case (_, 0) => readOf[Station](stationFixture(size), hit, 0)
    case (_, 1) => readOf[Station](stationFixture(size), hit, 1)
    case _      => readOf[Station](stationFixture(size), hit, 2)

  // Whether `optimize` found a perfect hash for the map of each kind of key, which a row of
  // `Read.Optimized` must have for its figures to mean what they say.
  def perfect(size: Int): scala.List[Boolean] =
    def perfected[key](map: Map[key, Int]): Boolean =
      scala.Universal.cast[Matchable](map).isInstanceOf[proscenium.PerfectMap[?, ?]]

    scala.List
      ( perfected(intFixture(size).optimized),
        perfected(textFixture(size).optimized),
        perfected(stationFixture(size).optimized) )

  // ─── sets ─────────────────────────────────────────────────────────────────────────────────

  inline def setOf[key](data: Fixture[key], operation: Int, rival: Int)
    ( using key is Discernible, Map.Shape[key, Int], Map.Shape[key, Any] )
  :   Any =

    val probes = if operation == 3 then data.misses else data.hits

    rival match
      case 0 => operation match
        case 0 => Set.from(data.elements)

        case 1 =>
          val keys = data.keys

          Set.build[key]: set =>
            var index = 0

            while index < keys.length do
              set.add(keys(index))
              index += 1

        case 2 | 3 =>
          val set = data.set
          var found = 0
          var index = 0

          while index < probes.length do
            if set.has(probes(index)) then found += 1
            index += 1

          found

        case 4 => data.set.fold(0) { (count, element) => count + 1 }
        case 5 => data.set :+ data.extra

        case 6 =>
          val keys = data.keys
          var set: Set[key] = Set[key]()
          var index = 0

          while index < keys.length do
            set = set :+ keys(index)
            index += 1

          set

        case _ =>
          scala.compiletime.summonInline[Set[key] is Discernible].equal(data.set, data.pair)

      case 1 => operation match
        case 0 => sci.HashSet.from(data.elements)

        case 1 =>
          val keys = data.keys
          val builder = sci.HashSet.newBuilder[key]
          var index = 0

          while index < keys.length do
            builder.addOne(keys(index))
            index += 1

          builder.result()

        case 2 | 3 =>
          val set = data.immutableSet
          var found = 0
          var index = 0

          while index < probes.length do
            if set.contains(probes(index)) then found += 1
            index += 1

          found

        case 4 => data.immutableSet.foldLeft(0) { (count, element) => count + 1 }
        case 5 => data.immutableSet.incl(data.extra)

        case 6 =>
          val keys = data.keys
          var set: sci.HashSet[key] = sci.HashSet.empty[key]
          var index = 0

          while index < keys.length do
            set = set.incl(keys(index))
            index += 1

          set

        case _ => data.immutableSet == data.immutablePair

      case 2 => operation match
        case 0 => scm.HashSet.from(data.elements)

        case 1 | 6 =>
          val keys = data.keys
          val set = scm.HashSet.empty[key]
          var index = 0

          while index < keys.length do
            set.add(keys(index))
            index += 1

          set

        case 2 | 3 =>
          val set = data.mutableSet
          var found = 0
          var index = 0

          while index < probes.length do
            if set.contains(probes(index)) then found += 1
            index += 1

          found

        case 4 => data.mutableSet.foldLeft(0) { (count, element) => count + 1 }
        case 5 => data.mutableSet.clone().addOne(data.extra)
        case _ => data.mutableSet == data.mutablePair

      case _ => operation match
        case 0 | 1 | 6 =>
          val keys = data.keys
          val set = new ju.HashSet[key]()
          var index = 0

          while index < keys.length do
            set.add(keys(index))
            index += 1

          set

        case 2 | 3 =>
          val set = data.javaSet
          var found = 0
          var index = 0

          while index < probes.length do
            if set.contains(probes(index)) then found += 1
            index += 1

          found

        case 4 =>
          val iterator = data.javaSet.iterator.nn
          var count = 0

          while iterator.hasNext do
            iterator.next()
            count += 1

          count

        case 5 =>
          val set = new ju.HashSet[key](data.javaSet)
          set.add(data.extra)
          set

        case _ => data.javaSet.equals(data.javaPair)

  def set(kind: Int, operation: Int, rival: Int, size: Int): Any = kind match
    case 0 => setOf[Int](intFixture(size), operation, rival)
    case 1 => setOf[Text](textFixture(size), operation, rival)
    case _ => setOf[Station](stationFixture(size), operation, rival)

  // ─── ledgers: operation 1 builds, 2 looks up, 4 iterates ──────────────────────────────────

  inline def ledgerOf[key](data: Fixture[key], operation: Int, rival: Int)
    ( using key is Discernible, Map.Shape[key, Int], Map.Shape[key, Any] )
  :   Any =

    val keys = data.keys
    val probes = data.hits

    rival match
      case 0 => operation match
        case 1 =>
          Ledger.build[key, Int]: ledger =>
            var index = 0

            while index < keys.length do
              ledger(keys(index)) = index
              index += 1

        case 2 =>
          val ledger = data.ledger
          var found = 0
          var index = 0

          while index < probes.length do
            if ledger.at(probes(index)).present then found += 1
            index += 1

          found

        case _ => data.ledger.fold(0) { (sum, entry) => sum + entry._2 }

      case 1 => operation match
        case 1 =>
          val builder = sci.VectorMap.newBuilder[key, Int]
          var index = 0

          while index < keys.length do
            builder.addOne((keys(index), index))
            index += 1

          builder.result()

        case 2 =>
          val map = data.vector
          var found = 0
          var index = 0

          while index < probes.length do
            if map.contains(probes(index)) then found += 1
            index += 1

          found

        case _ => data.vector.foldLeft(0) { (sum, entry) => sum + entry._2 }

      case _ => operation match
        case 1 =>
          val map = scm.LinkedHashMap.empty[key, Int]
          var index = 0

          while index < keys.length do
            map(keys(index)) = index
            index += 1

          map

        case 2 =>
          val map = data.linked
          var found = 0
          var index = 0

          while index < probes.length do
            if map.contains(probes(index)) then found += 1
            index += 1

          found

        case _ => data.linked.foldLeft(0) { (sum, entry) => sum + entry._2 }

  def ledger(kind: Int, operation: Int, rival: Int, size: Int): Any = kind match
    case 0 => ledgerOf[Int](intFixture(size), operation, rival)
    case _ => ledgerOf[Text](textFixture(size), operation, rival)

  // ─── shared cells, by one thread: operation 0 reads `probeCount` keys, 1 writes them ──────

  def shared(operation: Int, rival: Int, size: Int): Int =
    val data = intFixture(size)
    val probes = data.hits
    var found = 0
    var index = 0

    rival match
      case 0 =>
        val cell = sharedCell(size)

        while index < probes.length do
          val key = probes(index)

          if operation == 0 then (if cell(_.defines(key)) then found += 1)
          else
            val value = index
            cell(_(key) = value)

          index += 1

      case 1 =>
        val map = data.concurrent

        while index < probes.length do
          val key = probes(index)
          if operation == 0 then (if map.containsKey(key) then found += 1)
          else map.put(key, index)
          index += 1

      case _ =>
        val map = data.trie

        while index < probes.length do
          val key = probes(index)
          if operation == 0 then (if map.contains(key) then found += 1)
          else map.update(key, index)
          index += 1

    found

  // Whether every rival gives the same answers, which is what makes the timings comparable.
  def agree(size: Int): Boolean =
    val hits = if size == 0 then 0 else probeCount

    (0 to 2).forall: kind =>
      (0 to 3).forall: rival =>
        map(kind, 2, rival, size) == hits && map(kind, 3, rival, size) == 0
        && set(kind, 2, rival, size) == hits && set(kind, 3, rival, size) == 0
        && map(kind, 4, rival, size) == map(kind, 4, 0, size)
        && set(kind, 4, rival, size) == size && map(kind, 7, rival, size) == true
        && set(kind, 7, rival, size) == true
