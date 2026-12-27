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
package spectacular

import scala.quoted.Quotes
import scala.reflect

import anticipation.*
import denominative.*
import fulminate.*
import gigantism.*
import rudiments.*

object Showable:
  transparent inline given solvable: [value] => ((value is Showable) is Solvable) =
    Solvable("a value of "+Solvable.name[value]+" is not Showable")

  // The delimited rendering of any `Traversable`'s elements. `join` lives in `gossamer`,
  // above this module, so the joining happens at the `Iterator` level — the `Traversable`
  // bridge working as designed.
  private[spectacular] def enclose[values]
    ( values: values, left: String, separator: String, right: String )
    ( using traversable: values is Traversable )
  :   Text =

    val builder = TextBuilder()
    builder.append(left.tt)
    var first = true

    traversable.traverse(values).each: value =>
      if first then first = false else builder.append(separator.tt)
      builder.append(String.valueOf(value).nn.tt)

    builder.append(right.tt)
    builder()

  given showable: [value: Textualizable] => value is Showable = value.textual(_)
  given text: [text <: Text] => text is Showable = identity(_)
  given string: String is Showable = _.tt
  given char: Char is Showable = char => char.tt
  given long: Long is Showable = long => long.tt
  given int: Int is Showable = int => int.tt
  given short: Short is Showable = short => short.tt
  given byte: Byte is Showable = byte => byte.tt
  given message: Message is Showable = _.text
  given double: (decimalizer: DecimalConverter) => Double is Showable = decimalizer.decimalize(_)

  // Subtype-parametric so that a `Boolean` of a singleton type, such as a stable `val`'s, is
  // shown too: its own type is asked for where the value is the receiver of an extension.
  given boolean: [boolean <: Boolean] => (affirmation: Affirmation) => boolean is Showable =
    affirmation(_)

  given option: [value: Showable] => Option[value] is Showable = _.fold("none".tt)(value.text(_))
  given memory: Memory is Showable = _.text
  given enumeration: [enumeration <: reflect.Enum] => enumeration is Showable = _.identifier

  given set: [element: Showable] => Set[element] is Showable =
    set => enclose(set.map(_.show), "{", ", ", "}")

  // Subtype-parametric so a branded list (`List[e] & Populated`) shows too.
  given list: [element: Showable, list <: List[element]] => list is Showable =
    list => enclose(list.map(_.show), "[", ", ", "]")

  given sequence: [element: Showable] => Sequence[element] is Showable =
    sequence => enclose(sequence.map(_.show), "[ ", " ", " ]")

  given none: None.type is Showable = none => "none".tt

  given specializable: Specializable is Showable = value =>
    val name = runtimeClass(value).nn.getName.nn
    name.substring(name.lastIndexOf('.') + 1).nn.dropRight(1).toLowerCase.nn.tt

  given zerary: Ordinal is Showable = ordinal => s"${ordinal.n0}.₀".tt

  given typeRepr: (quotes: Quotes) => quotes.reflect.TypeRepr is Showable = repr =>
    stenography.internal.name(using repr.asType)

  // The short name of a type a macro holds: of one which is `Lucid`, by its evidence, which is
  // what `Type[topic].quoted` is; and of the stock API's own. There is deliberately none for
  // `gigantism.Type`, whose own `show` is the type in full, and is used as a key.
  given meta: [meta] => (quotes: Quotes) => Lucid[meta] is Showable =
    stenography.internal.name[meta](using _)

trait Showable extends Communicable:
  def text(value: Self): Text
  def message(value: Self): Message = Message(text(value))

  override def contramap[self2](lambda: self2 -> Self): self2 is Showable =
    value => text(lambda(value))
