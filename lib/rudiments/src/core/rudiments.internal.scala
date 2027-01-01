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
package rudiments

import scala.quoted.Quotes

import anticipation.*
import fulminate.*
import gigantism.*
import prepositional.*
import symbolism.*
import vacuous.*

object internal:
  opaque type Memory = Long
  opaque type Digit = 0 | 1 | 2 | 3 | 4 | 5 | 6 | 7 | 8 | 9

  @scala.annotation.targetName("And")
  object `&`:
    def unapply[value](value: value): Some[(value, value)] = Some((value, value))

  object Digit:
    def apply(char: Char): Optional[Digit] = apply(char - '0')

    def apply(int: Int): Optional[Digit] = int match
      case digit: Digit => digit
      case _            => Unset

  extension (digit: Digit)
    def int: Int = digit

    def char: Char = ('0' + int).toChar

  object Memory:
    given discernible: Memory is Discernible = summon[Long is Discernible]

    def apply(long: Long): Memory = long

    given comparable: Memory is Comparable = Comparable.long

    given zeroic: Memory is Zeroic:
      inline def zero: Memory = 0L

    given communicable: [memory <: Memory] => memory is Communicable =
      memory => Message(memory.text)

    given addable: Memory is Addable by Memory to Memory = Addable(_ + _)
    given subtractable: Memory is Subtractable by Memory to Memory = Subtractable(_ - _)
    given multiplicable: Memory is Multiplicable by Int to Memory = Multiplicable(_*_)
    given multiplicable2: Int is Multiplicable by Memory to Memory = Multiplicable(_*_)
    given divisible: Memory is Divisible by Int to Memory = Divisible(_/_)
    given divisible2: Memory is Divisible by Memory to Double = Divisible(_.toDouble/_)

    extension (left: Memory)
      def long: Long = left

      def text: Text = left.long.tt+" bytes"

  def probe[target: Lucid]: Macro[Nothing] =
    halt(23, 1, m"the type is ${Type[target].dealias.widen.show}")

  def name[target: Lucid]: Macro[Text] =
    // Under capture checking, inferred types reaching an inline call site are wrapped in
    // compiler-internal annotations (e.g. `Double @scala.caps.internal.inferred`), which would
    // otherwise leak into the rendered name. Strip any `scala.caps` annotation, recursing into
    // type arguments.
    def strip(tpe: Type): Type = tpe match
      case annotated@Type.Annotated(parent) =>
        val internal =
          annotated.annotation.tpe.symbol.lay(false): value =>
            Primitive.startsWith(value.fullName, "scala.caps")

        if internal then strip(parent) else tpe

      case applied: Type.Applied =>
        Type.Applied(strip(applied.constructor), applied.args.map(strip)*)

      case other =>
        other

    Term[Text, Text](strip(Type[target]).show)

  def reflectClass[target: Lucid]: Macro[Class[target]] =
    val name: String =
      Type[target].symbol.or(halt(m"the type ${Type[target].show} has no class")).fullName

    '{Universal.cast[Class[target]](Class.forName(${Term(name)}))}
