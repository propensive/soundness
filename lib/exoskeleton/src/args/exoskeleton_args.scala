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

import anticipation.*
import denominative.*
import denominative.dysasymptotics.linearSize
import gossamer.*
import rudiments.*
import symbolism.*
import vacuous.*
import murmuration.to

package interpreters:
  given simpleInterpreter: Interpreter:
    type Topic = List[Argument]

    def interpret(arguments: List[Argument]): List[Argument] = arguments
    def focus(arguments: List[Argument]): Optional[Argument] = Unset
    def find(arguments: List[Argument], flag: Flag): List[Argument] = Nil


    def read[operand: Interpretable](arguments: List[Argument], flag: Flag)
      ( using cli: Cli, discoverable: (? <: operand) is Discoverable )
    :   Optional[operand] =

      Unset

  given posixClusteringInterpreter: Interpreter:
    type Topic = Commandline

    def interpret(arguments: List[Argument]): Commandline = interpreter(arguments, true)
    def focus(commandline: Commandline): Optional[Argument] = commandline.focus
    def find(commandline: Commandline, flag: Flag): List[Argument] = commandline.at(flag)

    override def locate(commandline: Commandline, flag: Flag): Optional[List[Argument]] =
      commandline.locate(flag)


    def read[operand: Interpretable](commandline: Commandline, flag: Flag)
      ( using cli: Cli, discoverable: (? <: operand) is Discoverable )
    :   Optional[operand] =

      commandline.read(flag)

  given posixInterpreter: Interpreter:
    type Topic = Commandline

    def interpret(arguments: List[Argument]): Commandline = interpreter(arguments, false)
    def focus(commandline: Commandline): Optional[Argument] = commandline.focus
    def find(commandline: Commandline, flag: Flag): List[Argument] = commandline.at(flag)

    override def locate(commandline: Commandline, flag: Flag): Optional[List[Argument]] =
      commandline.locate(flag)


    def read[operand: Interpretable](commandline: Commandline, flag: Flag)
      ( using cli: Cli, discoverable: (? <: operand) is Discoverable )
    :   Optional[operand] =

      commandline.read(flag)

  private def interpreter(arguments: List[Argument], clustering: Boolean): Commandline =
    // The word the cursor is in, if any; only a completion has one. (Compared, not `present`:
    // an extension search inside the lambda, under `seek`'s live type variables, trips dotc's
    // `wildApprox` assertion, scala/scala3#24824.)
    val cursorArgument: Optional[Argument] = arguments.seek(_.cursor.present)

    def recur
      ( todo:        List[Argument],
        arguments:   List[Argument],
        current:     Optional[Argument],
        commandline: Commandline )
    :   Commandline =

      def push(): Commandline = current.lay(Commandline(arguments.reverse)): current =>
        // one parameter joins the few a command line has
        import denominative.dysasymptotics.linearEdit

        commandline.copy
          ( parameters = commandline.parameters.define(current, arguments.reverse) )

      def postprocess(commandline: Commandline): Commandline =
        val parameters2: Map[Argument, List[Argument]] =
          commandline.parameters.to[List].bind: (key, values) =>
            val flag = key.value

            if flag.starts(t"--") && flag.contains(t"=")
            then
              val key2 = key.copy(format = Argument.Format.EqualityPrefix)
              val value = key.copy(format = Argument.Format.EqualitySuffix)
              List(key2 -> (List(value) + values))
            else if flag.starts(t"-") && !flag.starts(t"--") && flag.length > 2
            then
              if clustering then
                val init =
                  List.range(0, flag.length - 2).map: index =>
                    key.copy(format = Argument.Format.CharFlag(index.z)) -> (Nil: List[Argument])

                val last = key.copy(format = Argument.Format.CharFlag((flag.length - 2).z))
                init + List((last, values))
              else
                List:
                  key.copy(format = Argument.Format.CharFlag(Prim)) ->
                    (List(key.copy(format = Argument.Format.FlagSuffix)) + values)

            else
              List(key -> values)

          . to[Map]

        // The flag the cursor belongs to: the cursor's own word when that is a flag, otherwise
        // the flag preceding the cursor's word, as the walk recorded it — never simply the last
        // flag seen, which is what made a flag's operand complete only when that flag was last
        // (#1964). The focus is then the piece of that flag under the cursor, after reformatting:
        // the `=`-split part, or the clustered character, that `register` matches against.
        val anchor: Optional[Argument] = cursorArgument.absolve match
          case argument: Argument if argument.value.starts(t"-") => argument
          case _                                                 => commandline.focus

        val focus2: Optional[Argument] = anchor.absolve match
          case anchor: Argument =>
            val focusCursor: Ordinal = anchor.cursor.or(anchor.value.length).z
            val candidates: Set[Argument] = parameters2.keys + parameters2.values.flat.to[Set]

            candidates.seek: argument =>
              anchor.position == argument.position && argument.contains(focusCursor)

          case _ =>
            Unset

        commandline.copy(parameters = parameters2, focus = focus2)

      todo.absolve match
        case head :: tail =>
          if head.value == t"--" then push().copy(postpositional = tail)
          else if head.value.starts(t"-") then recur(tail, Nil, head, push())
          else
            val commandline2 =
              if head.cursor.present then commandline.copy(focus = current) else commandline

            recur(tail, head :: arguments, current, commandline2)

        case Nil =>
          postprocess(push())

    recur(arguments, Nil, Unset, Commandline())

def arguments(using cli: Cli): List[Argument] = cli.arguments

// An escape hatch: conjures the erased `Effectful` capability outside an `execute` block. Code
// which uses it forgoes the guarantees `execute` provides — in particular, a `Requisite`
// unwrapped under a conjured `Effectful` may panic, since the missing-flag guard has not run.
inline def effectful[result](lambda: (erased effectful: Effectful) ?=> result): result =
  lambda(using !![Effectful])
