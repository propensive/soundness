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
package murmuration

import scala.quoted.*

// Rebuilds a map around a perfect hash of its keys, found and compiled while the program
// runs. `PerfectHash.search` looks for a program which separates the keys; the program is
// spliced into a `PerfectMap` subclass, as it would be by a macro, and that class is compiled
// by the staging compiler and loaded. A read of the result computes its key's slot with
// inline arithmetic and makes one comparison.
//
// Compiling a class takes the compiler a noticeable fraction of a second, and the first time
// several seconds, so this is for a map that is made once and read a great many times. It
// needs the compiler on the classpath, which is why it is a component of its own that nothing
// else depends upon.
object Optimizer:
  // One compiler for every map, made from the classloader that loaded this class, since that
  // is the one which can see `PerfectMap`.
  // The compiler insists on being used by one thread only, the first to use it, however the
  // others take their turns; so it has a thread of its own, and every map is compiled there.
  // A daemon, so that it never keeps a finished program alive.
  private lazy val worker: java.util.concurrent.ExecutorService =
    java.util.concurrent.Executors.newSingleThreadExecutor: runnable =>
      val thread = new Thread(runnable, "murmuration-optimizer")
      thread.setDaemon(true)
      thread

    . nn

  // `-experimental` because every Soundness class, `PerfectMap` among them, is compiled
  // under experimental language features and so may only be used by code that is too.
  private lazy val compiler: staging.Compiler =
    val options = scala.collection.immutable.List("-experimental")
    val settings = staging.Compiler.Settings.make(None, options)
    staging.Compiler.make(runtimeClass(this).getClassLoader.nn)(using settings)

  // The same map, read through a perfect hash of its keys; or the map as it was, if it has
  // too few entries to gain, or no perfect hash of its keys was found, or its keys are of no
  // kind that has one. Those kinds are two. A map which keeps its keys by an exact
  // `Discernible` of its own (an enumeration's, or a record's of one small field) is hashed by
  // the word that instance gives each key. Any other map must have keys that are all texts,
  // all `Int`s, all `Long`s or all `Char`s.
  def optimize[key, value](map: Map[key, value]): Map[key, value] =
    val words = if Map.size(map) > 4 then Map.words(map) else null
    if words == null then universal(map) else discerned(map, words)

  // A map whose keys its own exact instance tells apart, by the words of those keys: a read
  // asks the instance for its key's word, computes the slot, and compares two `Long`s.
  private def discerned[key, value](map: Map[key, value], words: scala.Array[Long])
  :   Map[key, value] =

    val count = Map.size(map)
    val hash = PerfectHash.search(words, 1)

    if hash == null then map else
      type Exact = Discernible.Exact[Any]

      type Maker =
        (scala.Array[Any], scala.Array[Long], Int, scala.Array[Int], Exact)
        =>  PerfectMap.Worded[Any, Any]

      val compilation: java.util.concurrent.Callable[Maker] = () =>
        given staging.Compiler = compiler

        staging.run:
          ' {
              ( slots:  scala.Array[Any],
                words:  scala.Array[Long],
                count:  Int,
                table:  scala.Array[Int],
                policy: Exact ) =>
                new PerfectMap.Worded[Any, Any](slots, words, count, table, policy):
                  def locate(word: Long, table: scala.Array[Int]): Int =
                    ${PerfectMap.discerning(hash, 'word)('table)}
            }

      val make: Maker = worker.submit(compilation).nn.get().nn
      val table: scala.Array[Int] = scala.Universal.cast[scala.Array[Int]](hash.table)

      Map.discerned(map, hash.capacity): (slots, words, policy) =>
        scala.Universal.cast[PerfectMap.Worded[key, value]]:
          make(slots, words, count, table, scala.Universal.cast[Exact](policy))

  private def universal[key, value](map: Map[key, value]): Map[key, value] =
    val count = Map.size(map)
    val iterator = Set.iterator(Map.keys(map))
    val words = new scala.Array[Long](count)
    var kinds: PerfectMap.Kind | Null = null
    var uniform = count > 4
    var position = 0

    // Bounded by the map's keys.
    while uniform && iterator.hasNext do
      val key: Any = iterator.next()
      val found = PerfectMap.kind(key)
      if position == 0 then kinds = found

      if found == null || found != kinds then uniform = false
      else words(position) = PerfectMap.word(key)

      position += 1

    val keyed = kinds
    val hash = if uniform && keyed != null then PerfectHash.search(words, 1) else null

    if hash == null || keyed == null then map else
      // The displacement table is handed to the generated class, not written into it: as a
      // literal, a table for a large map would overflow the JVM's limit on a method's size.
      type Maker = (scala.Array[Any], Int, scala.Array[Int]) => PerfectMap.Universal[Any, Any]

      val compilation: java.util.concurrent.Callable[Maker] = () =>
        given staging.Compiler = compiler

        staging.run:
          ' {
              (slots: scala.Array[Any], count: Int, table: scala.Array[Int]) =>
                new PerfectMap.Universal[Any, Any](slots, count, table):
                  def locate(key: Any, table: scala.Array[Int]): Int =
                    ${PerfectMap.indexing(keyed, hash, 'key)('table)}
            }

      val make: Maker = worker.submit(compilation).nn.get().nn
      val table: scala.Array[Int] = Universal.cast[scala.Array[Int]](hash.table)

      Map.perfect(map, hash.capacity): slots =>
        Universal.cast[PerfectMap.Universal[key, value]](make(slots, count, table))
