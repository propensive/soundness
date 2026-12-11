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

// A set whose elements are the keys of a table: what `Set.build` makes, and what the keys of
// a map are. The set is read through the table, so it tells its elements apart exactly as
// that table tells its keys, and the table's values are not looked at.
//
// `policy` is the instance the table keeps its keys by, or `null` for `==` and `##`.
private[proscenium] object KeyedSet:
  def empty[element](policy: Hashtable.Policy | Null): KeyedSet[element] =
    if policy == null
    then new KeyedSet[element](Universal.cast[MapTable[element, Any]](MapTable.empty), null)
    else
      val registry: Registry[element, Any]^ = new Registry[element, Any](policy)
      new KeyedSet[element](registry.result(), policy)

  def from[element](elements: IterableOnce[element]^, policy: Hashtable.Policy | Null)
  :   KeyedSet[element] =

    val builder: Registry[element, Any]^ = new Registry[element, Any](policy)
    val iterator = elements.iterator

    // Terminated by the source's own state.
    while iterator.hasNext do builder(iterator.next()) = ()

    new KeyedSet[element](builder.result(), policy)

private[proscenium] final class KeyedSet[element]
  ( val entries: MapTable[element, Any], val policy: Hashtable.Policy | Null )
extends SetTable[element]:

  def size: Int = entries.size
  def kept: Hashtable.Policy | Null = policy
  def contains(element: element): Boolean = entries.contains(element)
  def iterator: scala.collection.Iterator[element] = entries.keysIterator

  def foreach[result](lambda: element => result): Unit =
    entries.foreachEntry { (key, value) => lambda(key) }

  override def forall(predicate: element => Boolean): Boolean =
    entries.forallEntry { (key, value) => predicate(key) }

  def thaw(): Pool[element]^ =
    val pool: Pool[element]^ = new Pool[element](policy, null)
    pool.absorb(entries)
    pool
