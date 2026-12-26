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
package gossamer

import anticipation.*
import denominative.*
import hypotenuse.*
import prepositional.*
import rudiments.*
import symbolism.*
import vacuous.*
import murmuration.to

object Lexicon:
  def apply[element: Discernible]()(using Proximity by Int): Lexicon[element] =
    new Lexicon[element]:
      // The root, once there is a first term: an atomic cell, as a node's children are a
      // shared registry, so that a lexicon may be added to from any thread.
      private val lexicon: Atomic.Ref[Optional[Lexicon[element]]] = Atomic.Ref(Unset)

      def update(key: Text, value: element): Unit =
        lexicon().lay(if !lexicon.replace(Unset, Node(key, value)) then update(key, value)):
          _.update(key, value)

      def search(query: Text, radius: Int): Set[element] =
        lexicon().lay(Set())(_.search(query, radius))

  def apply(terms: List[Text])(using Proximity { type Triangulable = true } by Int): Lexicon[Text] =
    apply(terms.remap { term => term -> term }.to[Map])


  def apply[element: Discernible](terms: Map[Text, element])
    ( using Proximity { type Triangulable = true } by Int )
  :   Lexicon[element] =

    terms.to[List] match
      case (key, value) :: entries =>
        Node(key, value).tap: tree => entries.each(tree(_) = _)

      case _ => apply()


  class Node[element: Discernible](term: Text, value: element)(using Proximity by Int)
  extends Lexicon[element]:
    val children: Registry.Shared[Int, Lexicon[element]] = Registry.Shared()

    def update(key: Text, value: element): Unit =
      val distance = term.proximity(key)

      children(_.at(distance)).let(_(key) = value).or:
        children(_(distance) = new Node(key, value))

    def search(query: Text, radius: Int): Set[element] =
      val distance = query.proximity(term)

      val descendants: Set[element] =
        children(_.snapshot()).to[List].bind: (key, tree) =>
          if (distance - radius) <= key <= (distance + radius)
          then tree.search(query, radius).to[List]
          else Nil

        . to[Set]

      descendants + (if distance <= radius then Set(value) else Set[element]())

trait Lexicon[element]:
  def update(key: Text, value: element): Unit
  def search(query: Text, radius: Int): Set[element]
