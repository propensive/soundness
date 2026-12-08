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

import java.util.IdentityHashMap

import scala.collection.mutable as scm

import anticipation.*

// The state shared by the construction of `Syntax` trees: the names given to the binders of
// recursive types, and a cache of the trees already built. Nothing in it depends on where a tree
// will be written, since every choice which does (the qualification of names, the arrows of
// function types, and infix type aliases) is made by `Syntax.text` against an `Imports`; so
// `internal.name` shares one `Bindings` across a compilation run.
final class Bindings():
  private val names = IdentityHashMap[AnyRef, Text]()
  private val counters = scm.HashMap[Text, Int]()
  private[stenography] val cache = scm.HashMap[Any, Syntax]()

  // Each `export` forwarder met while building a tree, with the type at the end of its chain of
  // forwarders. A forwarder is recorded rather than replaced by its target, because whether the
  // target is any shorter to write depends on the scope, which a tree does not know.
  private[stenography] val forwarders = scm.HashMap[Designator, Designator]()

  // The forwarders, and their companions, whose target `reachable` says can be written by its
  // leaf alone, and which have that same leaf: they name the same type, so are written likewise.
  def forwarded(reachable: Designator => Boolean): scala.collection.immutable.List[Designator] =
    forwarders.iterator.collect:
      case (forwarder, target) if forwarder.name == target.name && reachable(target) =>
        scala.collection.immutable.List(forwarder, forwarder.companionObject)

    . flatten.toList

  def nameFor(binder: Matchable, candidate: => Text): Text =
    val key = Universal.cast[AnyRef](binder)
    val existing = names.get(key)

    if existing != null then existing
    else
      val base = candidate
      val n = counters.getOrElse(base, 0)
      counters(base) = n + 1
      val fresh = if n == 0 then base else s"$base${n + 1}".tt
      names.put(key, fresh)

      fresh
