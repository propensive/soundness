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
package exoskeleton

import beneficence.*
import vacuous.*

trait Interpreter extends Findable:
  type Topic

  def interpret(arguments: List[Argument]): Topic
  def focus(topic: Topic): Optional[Argument]
  def find(topic: Topic, flag: Flag): List[Argument]

  // How many of the separate words which follow an occurrence of `flag` are its values, or
  // `Unset` for every one of them, up to the next flag. The flag says what it is, and
  // `valued` whether its type takes a value at all (a switch's does not); what is made of
  // that is the interpreter's choice, and so an application's, made once by the interpreter
  // it imports. This is the reading as declared: nothing for a switch, every word for a
  // `variadic` flag, and one word for any other. A value joined to its flag (`--key=value`)
  // is that flag's whatever this says, and counts towards it.
  def uptake(flag: Flag, valued: Boolean): Optional[Int] =
    if !valued then 0 else if flag.variadic then Unset else 1

  // The arguments which are no flag's: neither a flag nor a value of one. `uptake` answers,
  // for the argument a flag was written as, how many of the separate words which follow it
  // are its values (`Unset` for all of them).
  def operands(topic: Topic, uptake: Argument => Optional[Int]): List[Argument]

  // The flag's operand arguments, or `Unset` if the flag itself was not specified — so a
  // present flag with a malformed operand can be distinguished from a missing one. They are
  // the words which the flag takes, by `uptake`, and no more; `valued` is whether the flag's
  // type takes a value. Defaulted for interpreters which cannot make the distinction.
  def locate(topic: Topic, flag: Flag, valued: Boolean = true): Optional[List[Argument]] = Unset

  def read[operand: Interpretable](topic: Topic, flag: Flag)
    ( using cli: Cli, discoverable: (? <: operand) is Discoverable )
  :   Optional[operand]
