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
package chiaroscuro

import scala.reflect.*

import anticipation.*
import denominative.*
import gossamer.*
import rudiments.*
import spectacular.*
import symbolism.*
import vacuous.*

// A decomposition is rendered whole, so counting a sequence's elements (for the `[..n..]`
// summary and for the last-element test while indenting) is a linear walk of a list that is
// about to be walked anyway.
import proscenium.dysasymptotics.linearSize

object Decomposition:
  def apply(optional: Optional[Decomposition]): Decomposition = optional.or:
    Decomposition.Primitive(t"Unset", t"Unset", Unset)

  // An explicit instance to avoid deriving `Inspectable[Decomposition]`, whose derived anon
  // class the Scala.js pipeline rejects (the `text` parameter acquires a fresh capture var,
  // unlike the JVM pipeline). Hand-written SAMs are unaffected. (Compiler divergence; see
  // #1520 and the identical laundering in `yossarian`.)
  given inspectable: Decomposition is Inspectable = _.text

  // Each case holds the value it decomposes, of any type, as `ref`: a decomposition compares
  // itself, by its fields, and that value by its own `equals`.
  given discernible: [decomposition <: Decomposition] => (decomposition is Discernible) =
    scala.Universal.cast[decomposition is Discernible](proscenium.Equatable.Universal)

enum Decomposition:
  case Primitive(typeName: Text, value: Text, ref: Any)
  case Product(name: Text, values: Map[Text, Decomposition], ref: Any)
  case Sequence(name: Text, values: List[Decomposition], ref: Any)
  case Sum(name: Text, value: Decomposition, ref: Any)

  def ref: Any

  // Hoisted out of the `remap` lambda below: a `t"…"` interpolation as a combinator lambda's
  // direct body trips the `wildApprox` crash.
  private def field(key: Text, value: Decomposition): Text = t"$key: ${value.text}"

  def text2: Text = this match
    case Primitive(_, text, _)  => text
    case Sum(name, value, _)    => t"$name:${value.text}"
    case Sequence(_, values, _) => values.map(_.text).join(t"[", t", ", t"]")

    case Product(name, values, _) =>
      val fields: List[Text] = values.remap: (key, value) => field(key, value)
      t"$name(${fields.join(t", ")}"

  def short: Text = this match
    case Primitive(_, text, _)  => text
    case Sum(name, value, _)    => t"$name:${value.short}"
    case Sequence(_, values, _) => t"[..${values.size}..]"
    case Product(name, _, _)    => name

  def text: Text =
    Text.build:
      multiline(0)

  def multiline(indent: Int = 0, newline: Boolean = true)(using TextBuilder aka "builder"): Unit =
    val space = t"  "

    this match
      case Primitive(typeName, text, _) => append(text)

      case Sum(name, value, _) =>
        if newline then
          append(t"\n")
          append(space*indent)

        append(t"$name.")
        value.multiline(indent, false)

      case Sequence(name, values, _) =>
        if newline then
          append(t"\n")
          append(space*indent)

        val last = values.size

        values.each: item =>
          append(ordinal.show)
          append(t": ")
          item.multiline(indent + 1, true)

          if ordinal < last - 1 then append(t"\n"+(space*indent))

      case Product(name, values, _) =>
        if newline then
          append(t"\n")
          append(space*indent)

        append(t"$name:")
        val last = values.size
        append(t"\n"+(space*indent))

        values.each: (key, value) =>
          append(t"$space$key:")
          value.multiline(indent + 2, true)

          if ordinal < last - 1 then append(t"\n"+(space*indent))
