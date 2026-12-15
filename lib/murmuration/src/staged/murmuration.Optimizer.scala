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


  // The same map, read through a perfect hash of its keys; or the map as it was, if it has too
  // few entries to gain, or its keys are kept by no instance that can be found (see
  // `Map.discernible`), or no perfect hash of them was found. Keys kept by an exact instance
  // (an enumeration's, a number's, or a record's of one small field) are hashed by the words it
  // gives them, and a read compares two `Long`s; keys kept by any other (a text's, or a record's
  // of more than one word) by their digests, or their hashes under a seed found to separate
  // them, and a read which matches one is confirmed by the instance.
  def optimize[key, value](map: Map[key, value]): Map[key, value] =
    val instance = if Map.size(map) > 4 then Map.discernible(map) else null
    if instance == null then map else laid(map, instance)

  // The same set, read through a perfect hash of its elements, which are the keys of a perfect
  // map with no values; or the set as it was, in the same cases as a map is left as it was.
  def optimize[element](set: Set[element]): Set[element] =
    val keyed = Set.keyed(set)
    val optimized = optimize(keyed)

    scala.Universal.cast[Matchable](optimized) match
      case table: PerfectMap[?, ?] =>
        Set.perfected(scala.Universal.cast[PerfectMap[element, Any]](table))

      case _ =>
        set

  private def laid[key, value](map: Map[key, value], instance: key is Discernible)
  :   Map[key, value] =

    val discernible = scala.Universal.cast[Any is Discernible](instance)
    val keys = scala.collection.immutable.List.from(Set.iterator(Map.keys(map)))

    PerfectMap.search(keys, discernible) match
      case None =>
        map

      case Some(found) =>
        val count = Map.size(map)

        type Maker = (PerfectMap.Layout, Any is Discernible) => PerfectMap[Any, Any]

        val compilation: java.util.concurrent.Callable[Maker] = () =>
          given staging.Compiler = compiler

          staging.run:
            ' {
                (layout: PerfectMap.Layout, kept: Any is Discernible) =>
                  ${PerfectMap.generate[Any, Any](discernible, found, 'layout, 'kept)}
              }

        val make: Maker = worker.submit(compilation).nn.get().nn

        val table = found.hash match
          case null              => PerfectMap.tabled()
          case hash: PerfectHash => hash.table

        Map.discerned(map, found.capacity, instance): (slots, words, kept) =>
          val layout = PerfectMap.Layout(slots, words, count, table)

          scala.Universal.cast[PerfectMap[key, value]]:
            make(layout, scala.Universal.cast[Any is Discernible](kept))
