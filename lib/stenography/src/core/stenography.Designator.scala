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
package stenography

import anticipation.*
import denominative.*
import rudiments.*
import symbolism.*
import vacuous.*

object Designator:
  // Every designator is interned: the constructors of its cases are private, and `top`, `term`
  // and `member` (and so `apply`, `child`, `companionObject` and `companionType`) are the only
  // ways to one. So two designators which are the same name are the same instance, and each
  // is told apart by the serial number it was given when it was first made. Rendering a name
  // looks designators up in the sets of an `Imports` many times over, and comparing nested
  // designators structurally was prominent in the cost of explaining a missing given (#2318).
  //
  // A designator is found by what it is made of: which case it is, its parent's number and
  // its name. The table holds each weakly, so it keeps no designator alive, and forgets the
  // key of one which has been collected. A number is never used twice, and is not the same
  // from one run to the next.
  given discernible: Designator is Discernible = Discernible.by[Designator](_.id)

  private case class Key(form: Int, parent: Long, name: Text)

  private final class Entry
    ( designator: Designator, val key: Key, queue: java.lang.ref.ReferenceQueue[Designator] )
  extends java.lang.ref.WeakReference[Designator](designator, queue)

  private val interned: java.util.HashMap[Key, Entry] = java.util.HashMap()
  private val collected: java.lang.ref.ReferenceQueue[Designator] = java.lang.ref.ReferenceQueue()
  private val serial: java.util.concurrent.atomic.AtomicLong = java.util.concurrent.atomic.AtomicLong()
  private val mutex: Mutex = Mutex()

  private[stenography] def next(): Long = serial.incrementAndGet()

  private def intern(form: Int, parent: Long, name: Text)(make: => Designator): Designator = mutex:
    var stale = collected.poll()

    // Terminated by the queue's own state.
    while stale != null do
      val entry = Universal.cast[Entry](stale)
      interned.remove(entry.key, entry)
      stale = collected.poll()

    val key = Key(form, parent, name)
    val existing = interned.get(key)
    val instance = if existing == null then null else existing.get()

    if instance != null then instance else
      val designator = make
      interned.put(key, Entry(designator, key, collected))
      designator

  def top(name: Text): Designator = intern(0, 0L, name)(new Top(name))

  def term(parent: Designator, name: Text): Designator =
    intern(1, parent.id, name)(new Term(parent, name))

  def member(parent: Designator, name: Text): Designator =
    intern(2, parent.id, name)(new Type(parent, name))

  def apply(text: Text): Designator =
    def recur(i: Ordinal, start: Ordinal, designator: Optional[Designator]): Designator =
      def next = text.segment(start thru i - 1)

      text(i) match
        case Unset => designator.lay(top(next))(term(_, next))
        case '.'   => recur(i + 1, i + 1, designator.lay(top(next))(term(_, next)))
        case '#'   => recur(i + 1, i + 1, designator.lay(top(next))(member(_, next)))
        case char  => recur(i + 1, start, designator)

    recur(Prim, Prim, Unset)

enum Designator:
  case Top private[stenography] (name: Text)
  case Term private[stenography] (parent0: Designator, name: Text)
  case Type private[stenography] (parent0: Designator, name: Text)

  // The number this designator was given when it was made, which no other has.
  val id: Long = Designator.next()

  // Interning makes a designator the only one of its name, so it is equal to itself alone.
  // The overrides serve the standard library's sets and maps which are still keyed by
  // designators, and go when those do.
  override def hashCode: Int = java.lang.Long.hashCode(id*0x9E3779B97F4A7C15L)
  override def equals(that: Any): Boolean = Universal.eq(this, Universal.cast[AnyRef](that))

  def name: Text

  def child(name: Text, isType: Boolean) =
    if isType then Designator.member(this, name) else Designator.term(this, name)

  def qualified: Text = text(using Imports.empty)

  def companionObject: Designator = this match
    case Type(parent, name) => Designator.term(parent, name)
    case other              => other

  def companionType: Designator = this match
    case Term(parent, name) => Designator.member(parent, name)
    case other              => other

  def parent: Optional[Designator] = this match
    case Type(parent, _) => parent
    case Term(parent, _) => parent
    case Top(_)          => Unset

  def symbol(typeSymbol: Text = "#", termSymbol: Text = "."): Text = parent match
    case Type(_, _) => typeSymbol
    case Term(_, _) => termSymbol
    case Top(_)     => termSymbol
    case _          => ""

  def render: Text = this match
    case Top(name)          => name
    case Type(parent, name) => s"${parent.render}${symbol("⌗")}$name".tt
    case Term(parent, name) => s"${parent.render}${symbol("⌗")}$name".tt

  def text(using imports: Imports): Text =
    if imports.hasDirect(this) then name else parent.lay(name): parent =>
      if imports.has(parent) then name else s"${parent.text}${symbol("#")}$name".tt
