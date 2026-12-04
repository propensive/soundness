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
package distillate

import scala.quoted.Quotes
import scala.reflect

import anticipation.*
import fulminate.*
import gigantism.*
import prepositional.*
import vacuous.*

object internal:
  def strictFailure[value: Lucid](format: Term of String)(using Quotes): Term of Nothing =
    val name = Type[value].dealias.show
    val library = format.constant.or(halt(m"the name of the format is not a literal")).tt

    halt:
      m"$library: $name has no direct codec, and `codecs.strict` does not take the derived one"

  def enumerable[enumeration <: reflect.Enum: Lucid](using Quotes)
  :   Term of (enumeration is Enumerable) =

    val shown = Type[enumeration].show
    val symbol = Type[enumeration].classSymbol.or(halt(m"$shown is not an enumeration"))

    val allValues =
      symbol.companion.let: companion =>
        companion.method("values".tt).let(companion.ref.select(_))
      . or(halt(m"enum $shown is not a simple choice"))

    // The cases' names are the texts a value is found by, unless the enumeration says
    // otherwise by overriding `toString`; then the names are only known by asking each value.
    val renamed = symbol.method("toString".tt).present

    val cases: scala.collection.immutable.List[(Int, String)] =
      if renamed then scala.collection.immutable.Nil
      else List.iterator(symbol.children).map(_.name.s).toList.zipWithIndex.map(_.swap)

    ' {
        new Enumerable:
          type Self = enumeration
          val name: Text = ${Term(shown.s)}.tt

          override def value(name: Text): vacuous.Optional[enumeration] =
            val text: String = name.s

            $ {
                val hashed = PerfectHash.dispatch(cases, 'text, Term(-1))

                if hashed == null then '{indexed(name)} else '{numbered($hashed)}
              }

          val values: Array[enumeration]^{} =
            ${allValues.narrow[scala.Array[enumeration]]}

            . asInstanceOf[Array[enumeration]^{}]
      }
