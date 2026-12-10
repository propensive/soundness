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

import scala.collection.immutable as sci

// A set which is written in place, as a `Registry` is a map which is: `Pool[element]()` makes
// one to hold, `Set.build` lends one to its block, and `Set.freeze` makes one an ordinary
// immutable `Set` without copying it. One with a `filler` is filling an unboxed table, which
// the operations reach directly where they know the element type; any other is a `Registry`
// whose keys are the elements.
final class Pool[element] private[proscenium]
  ( policy: Hashtable.Policy | Null, val filler: Unboxed.BoxedSet | Null )
extends scala.caps.Mutable:
  private val entries: Registry[element, Any]^ = new Registry[element, Any](policy)

  def size: Int = if filler != null then filler.held else entries.size

  // The three operations on an element, boxed. `set.has(element)`, `set.add(element)` and
  // `set.remove(element)` are the extensions below, which come to these unless they can do
  // better.
  def holds(element: element): Boolean =
    if filler != null then filler.holds(element) else entries.holds(element)

  update def put(element: element): Unit =
    if filler != null then filler.include(element) else entries.put(element, ())

  update def discard(element: element): Boolean =
    if filler != null then filler.exclude(element) else entries.discard(element)

  // Empties the set, which is then as it was when it was made.
  update def clear(): Unit = if filler != null then filler.reset() else entries.clear()

  private[proscenium] update def result(): sci.Set[element] =
    if filler != null then Universal.cast[sci.Set[element]](filler.finish())
    else new KeyedSet[element](entries.result(), policy)

object Pool:
  // A new pool, which is the kind of table `Set.build` would make for the same type.
  def apply[element]()(using discernible: element is Discernible, shape: Map.Shape[element, Any])
  :   Pool[element]^ =

    val filler: Unboxed.BoxedSet | Null = if discernible.native then shape.gatherer() else null

    if filler != null then new Pool[element](null, filler)
    else if discernible.native then new Pool[element](null, null)
    else new Pool[element](Hashtable.policy(discernible), null)

  // The operations on a pool's elements. Where the element type is known to be that of
  // an unboxed table, and the pool is filling one, each reaches it with a primitive; any
  // other goes to the boxed method of the pool. (The type parameter is in backticks in the
  // patterns because a lower-case name in a type pattern would otherwise bind a new type,
  // which anything matches.)
  extension [element](pool: Pool[element]^)
    inline def has(element: element): Boolean =
      scala.compiletime.summonFrom:
        case given (`element` =:= Int) => pool.filler match
          case filler: Unboxed.IntGatherer => filler.has(Universal.cast[Int](element))
          case _                           => pool.holds(element)

        case given (`element` =:= Long) => pool.filler match
          case filler: Unboxed.LongGatherer => filler.has(Universal.cast[Long](element))
          case _                           => pool.holds(element)

        case given (`element` =:= Char) => pool.filler match
          case filler: Unboxed.CharGatherer => filler.has(Universal.cast[Char](element))
          case _                           => pool.holds(element)

        case given (`element` =:= Short) => pool.filler match
          case filler: Unboxed.ShortGatherer => filler.has(Universal.cast[Short](element))
          case _                           => pool.holds(element)

        case given (`element` =:= Byte) => pool.filler match
          case filler: Unboxed.ByteGatherer => filler.has(Universal.cast[Byte](element))
          case _                           => pool.holds(element)

        case _ =>
          pool.holds(element)

    inline def add(element: element): Unit =
      scala.compiletime.summonFrom:
        case given (`element` =:= Int) => pool.filler match
          case filler: Unboxed.IntGatherer => filler.add(Universal.cast[Int](element))
          case _                           => pool.put(element)

        case given (`element` =:= Long) => pool.filler match
          case filler: Unboxed.LongGatherer => filler.add(Universal.cast[Long](element))
          case _                           => pool.put(element)

        case given (`element` =:= Char) => pool.filler match
          case filler: Unboxed.CharGatherer => filler.add(Universal.cast[Char](element))
          case _                           => pool.put(element)

        case given (`element` =:= Short) => pool.filler match
          case filler: Unboxed.ShortGatherer => filler.add(Universal.cast[Short](element))
          case _                           => pool.put(element)

        case given (`element` =:= Byte) => pool.filler match
          case filler: Unboxed.ByteGatherer => filler.add(Universal.cast[Byte](element))
          case _                           => pool.put(element)

        case _ =>
          pool.put(element)

    // Removes an element, and says whether it was there.
    inline def remove(element: element): Boolean =
      scala.compiletime.summonFrom:
        case given (`element` =:= Int) => pool.filler match
          case filler: Unboxed.IntGatherer => filler.remove(Universal.cast[Int](element))
          case _                           => pool.discard(element)

        case given (`element` =:= Long) => pool.filler match
          case filler: Unboxed.LongGatherer => filler.remove(Universal.cast[Long](element))
          case _                           => pool.discard(element)

        case given (`element` =:= Char) => pool.filler match
          case filler: Unboxed.CharGatherer => filler.remove(Universal.cast[Char](element))
          case _                           => pool.discard(element)

        case given (`element` =:= Short) => pool.filler match
          case filler: Unboxed.ShortGatherer => filler.remove(Universal.cast[Short](element))
          case _                           => pool.discard(element)

        case given (`element` =:= Byte) => pool.filler match
          case filler: Unboxed.ByteGatherer => filler.remove(Universal.cast[Byte](element))
          case _                           => pool.discard(element)

        case _ =>
          pool.discard(element)
