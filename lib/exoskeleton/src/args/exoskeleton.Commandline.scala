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

import scala.language.experimental.pureFunctions

import contingency.*
import rudiments.*
import rudiments.sortingAlgorithms.timsort
import symbolism.*
import vacuous.*
import murmuration.to

case class Commandline
  ( positional:     List[Argument]                = Nil,
    parameters:     Map[Argument, List[Argument]] = Map(),
    postpositional: List[Argument]                = Nil,
    focus:          Optional[Argument]            = Unset ):

  // Every word which follows the flag, whatever it takes.
  def at(flag: Flag): List[Argument] = locate(flag).or(Nil)

  // The words which follow one occurrence of a flag, as those it takes and those it leaves.
  // A value joined to the flag (`--key=value`, or `-kvalue` where flags are not clustered) is
  // a piece of the flag's own word, so it is the flag's whatever `uptake` says; of the
  // separate words, the flag takes as many as `uptake` allows, less one for a value which was
  // joined, and `Unset` allows them all. A word is taken or left, never both, which is what
  // makes the words left over the operands.
  private def divide(words: List[Argument], uptake: Optional[Int])
  :   (List[Argument], List[Argument]) =

    def recur(todo: List[Argument], quota: Optional[Int], taken: List[Argument])
    :   (List[Argument], List[Argument]) =

      todo.absolve match
        case head :: tail =>
          val joined = head.format match
            case Argument.Format.Full => false
            case _                    => true

          if joined || quota.lay(true)(_ > 0)
          then recur(tail, quota.let(_ - 1), head :: taken)
          else (taken.reverse, todo)

        case Nil =>
          (taken.reverse, Nil)

    recur(words, uptake, Nil)

  // The arguments which are no flag's: those before the first flag, those which the flags
  // leave, and those after `--`, in the order they were written. `uptake` says how many of the
  // separate words after the argument a flag was written as are its values.
  def operands(uptake: Argument => Optional[Int]): List[Argument] =
    val spare: List[Argument] =
      parameters.to[List].order(_(0).position).bind: (key, words) => divide(words, uptake(key))(1)

    positional + spare + postpositional

  // The flag's operands: those of its first occurrence, or, for a repeatable flag, of every
  // occurrence in command-line order; of each occurrence, as many of the words which follow
  // it as `uptake` allows, and every one for `Unset`. Unlike `at`, distinguishes a flag which
  // is absent (`Unset`) from one which is present with no operands (`Nil`), which `validate`
  // needs in order to tell a missing flag from a malformed one.
  def locate(flag: Flag, uptake: Optional[Int] = Unset): Optional[List[Argument]] =
    val occurrences: List[(Argument, List[Argument])] =
      parameters.to[List].filter { (key, _) => flag.matches(key) }.order(_(0).position)

    val result: Optional[List[Argument]] = occurrences.absolve match
      case Nil                  => Unset
      case _ if flag.repeatable => occurrences.bind: (_, words) => divide(words, uptake)(0)
      case (_, words) :: _      => divide(words, uptake)(0)

    result

  def read[operand: Interpretable](flag: Flag, uptake: Optional[Int] = Unset)
    ( using cli: Cli, discoverable: (? <: operand) is Discoverable )
  :   Optional[operand] =

    cli.register(flag, discoverable, operand.operandName)

    locate(flag, uptake).let: operands =>
      cli.present(flag)
      safely(operand.interpret(operands))
