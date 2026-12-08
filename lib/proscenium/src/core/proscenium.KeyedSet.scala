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

// A set whose elements are the keys of a map, as a standard-library immutable set, so that it
// can stand behind the opaque `Set` beside the library's own. It is what `Set.build` makes,
// and what the keys of a map kept by a `Discernible` of its own are: the map is a flat table
// or the trie it grows on its first update (see `Hashtable` and `KeyedMap`), and the set is
// read and updated through it, so it tells its elements apart exactly as that map tells its
// keys. The map's values are not looked at.
//
// `policy` is the instance the map keeps its keys by, or `null` for `==` and `##`. Every
// operation of the standard library's that gives another set of the same element type — a
// union, an intersection, a difference — builds it by the same policy, as a table; one that
// makes a set of another element type builds that afresh.
private[proscenium] object KeyedSet:
  def empty[element](policy: Hashtable.Policy | Null): KeyedSet[element] =
    if policy == null then new KeyedSet[element](sci.Map.empty[element, Any], null)
    else
      val discernible = Universal.cast[element is Discernible](policy)
      new KeyedSet[element](KeyedMap.empty[element, Any](discernible), policy)

  def from[element](elements: IterableOnce[element]^, policy: Hashtable.Policy | Null)
  :   KeyedSet[element] =

    val builder: Map.Builder[element, Any]^ = new Map.Builder[element, Any](policy)
    val iterator = elements.iterator

    // Terminated by the source's own state.
    while iterator.hasNext do builder(iterator.next()) = ()

    new KeyedSet[element](builder.result(), policy)

private[proscenium] final class KeyedSet[element]
  ( entries: sci.Map[element, Any], val policy: Hashtable.Policy | Null )
extends sci.AbstractSet[element]:

  override def size: Int = entries.size
  override def knownSize: Int = entries.size
  override def isEmpty: Boolean = entries.isEmpty
  override def empty: sci.Set[element] = KeyedSet.empty[element](policy)

  def contains(element: element): Boolean = entries.contains(element)
  def iterator: scala.collection.Iterator[element] = entries.keysIterator

  override def foreach[result](lambda: element => result): Unit =
    entries.foreachEntry: (key, value) => lambda(key)

  def incl(element: element): sci.Set[element] =
    if entries.contains(element) then this
    else new KeyedSet[element](entries.updated(element, ()), policy)

  def excl(element: element): sci.Set[element] =
    if !entries.contains(element) then this
    else new KeyedSet[element](entries.removed(element), policy)

  override protected def fromSpecific(elements: IterableOnce[element]^): sci.Set[element] =
    KeyedSet.from(elements, policy)

  override protected def newSpecificBuilder
  :   scala.collection.mutable.Builder[element, sci.Set[element]] =

    sci.Vector.newBuilder[element].mapResult(KeyedSet.from(_, policy))
