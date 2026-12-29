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

import soundness.*

// Unit coverage for the two POSIX `Interpreter` givens (#559), pinning them against
// each other: under `posixClusteringInterpreter` a short flag longer than two
// characters expands one flag per character (`-abc` ≡ `-a -b -c`), while under
// `posixInterpreter` the same argument is the flag `-a` with operand `bc`. Queries go
// through the given's own `interpret`/`locate` surface, so the path a real `Cli`
// exercises is the path under test. `locate` distinguishes a present flag with no
// operands (`Nil`) from an absent one (`Unset`).
object InterpreterTests extends Suite("cli-interpreter", m"Commandline interpreter tests"):
  // Renders a `locate` outcome as `Text` (the union `Optional[List[Text]]` has no
  // `CanEqual` against a plain list): `absent` for an unspecified flag, otherwise the
  // operands space-joined in brackets, so a present flag with no operands reads `[]`.
  private def reading(interpreter: Interpreter, flag: Flag, arguments: Text*): Text =
    val topic = interpreter.interpret(Cli.arguments(arguments))
    interpreter.locate(topic, flag).lay(t"absent"): operands =>
      t"[${operands.map(_()).join(t" ")}]"

  // The operands of a command line on which `flags` have been read, each with whether its
  // type takes a value: what a `Cli` tells the interpreter of the flags a command reads. A
  // flag which is not among them takes nothing, as one which was never read does.
  private def operands(interpreter: Interpreter, flags: List[(Flag, Boolean)], arguments: Text*)
  :   Text =

    val topic = interpreter.interpret(Cli.arguments(arguments))

    def uptake(key: Argument): Optional[Int] =
      flags.seek { (flag, _) => flag.matches(key) }.lay(0): (flag, valued) =>
        interpreter.uptake(flag, valued)

    interpreter.operands(topic, uptake).map(_()).join(t" ")

  // A command as a `Cli` runs it, for the operands which are asked of the `Cli` itself.
  private def invoking[result](arguments: Text*)(command: Cli ?=> result)(using Interpreter)
  :   result =

    import stdios.muteStdio

    val invocation =
      Invocation
        ( Cli.arguments(arguments),
          environments.emptyEnvironment,
          workingDirectories.javaBaseWorkingDirectory,
          summon[Stdio],
          true,
          Login(t"tester", Unset) )

    command(using invocation)

  def run(): Unit =
    val clustering = interpreters.posixClusteringInterpreter
    val posix = interpreters.posixInterpreter
    val greedy = interpreters.posixGreedyInterpreter
    val greedyClustering = interpreters.posixGreedyClusteringInterpreter
    val simple = interpreters.simpleInterpreter

    val failFast: Flag = Switch(t"fail-fast", aliases = List('f'))
    val limit: Flag = Flag[Int](t"limit", aliases = List('l'))
    val tag: Flag = Flag[List[Text]](t"tag", repeatable = true)
    val files: Flag = Flag[List[Text]](t"files", variadic = true)

    suite(m"Operands"):
      test(m"a word after a switch is an operand"):
        operands(posix, List(failFast -> false), t"--fail-fast", t"Suite.test")
      . assert(_ == t"Suite.test")

      test(m"a valued flag takes the word after it, and no more"):
        operands(posix, List(limit -> true), t"--limit", t"10", t"Suite.test")
      . assert(_ == t"Suite.test")

      test(m"a value joined with `=` leaves the next word an operand"):
        operands(posix, List(limit -> true), t"--limit=10", t"Suite.test")
      . assert(_ == t"Suite.test")

      test(m"a value joined to a short flag leaves the next word an operand"):
        operands(posix, List(limit -> true), t"-l10", t"Suite.test")
      . assert(_ == t"Suite.test")

      test(m"a value joined to a switch is not an operand"):
        operands(posix, List(failFast -> false), t"--fail-fast=yes", t"Suite.test")
      . assert(_ == t"Suite.test")

      test(m"words before the first flag are operands"):
        operands(posix, List(limit -> true), t"one", t"two", t"--limit", t"10", t"three")
      . assert(_ == t"one two three")

      test(m"every word after `--` is an operand, a flag among them too"):
        operands(posix, List(limit -> true), t"--limit", t"10", t"--", t"--fail-fast", t"x")
      . assert(_ == t"--fail-fast x")

      test(m"a repeatable flag takes one word each time it is given"):
        operands(posix, List(tag -> true), t"--tag", t"a", t"--tag", t"b", t"Suite.test")
      . assert(_ == t"Suite.test")

      test(m"a variadic flag takes every word up to the next flag"):
        operands
          ( posix, List(files -> true, failFast -> false), t"--files", t"a", t"b", t"c",
            t"--fail-fast", t"x" )
      . assert(_ == t"x")

      test(m"a variadic flag leaves the words after `--`"):
        operands(posix, List(files -> true), t"--files", t"a", t"b", t"--", t"x")
      . assert(_ == t"x")

      test(m"a flag which was never read takes nothing"):
        operands(posix, Nil, t"--limit", t"10", t"x")
      . assert(_ == t"10 x")

      test(m"each occurrence of a flag which is not repeatable takes its word"):
        operands(posix, List(limit -> true), t"--limit", t"1", t"--limit", t"2", t"x")
      . assert(_ == t"x")

      test(m"the word after a cluster of switches is an operand"):
        val flags = List(Switch('a') -> false, Switch('b') -> false)
        operands(clustering, flags, t"-ab", t"x")
      . assert(_ == t"x")

      test(m"the last flag of a cluster takes the word after it"):
        val flags = List(Switch('a') -> false, Flag[Int]('b') -> true)
        operands(clustering, flags, t"-ab", t"10", t"x")
      . assert(_ == t"x")

      test(m"the simple interpreter has every argument as an operand"):
        operands(simple, List(limit -> true), t"--limit", t"10", t"x")
      . assert(_ == t"--limit 10 x")

    suite(m"Greedy interpreters"):
      test(m"a greedy valued flag takes every word up to the next flag"):
        operands(greedy, List(limit -> true, failFast -> false), t"--limit", t"10", t"x")
      . assert(_ == t"")

      test(m"a greedy switch still takes nothing"):
        operands(greedy, List(failFast -> false), t"--fail-fast", t"x")
      . assert(_ == t"x")

      test(m"a greedy flag reads every word after it"):
        reading(greedy, limit, t"--limit", t"10", t"x")
      . assert(_ == t"[10 x]")

      test(m"a greedy flag reads a following word with its joined value"):
        reading(greedy, Flag('a'), t"-abc", t"x")
      . assert(_ == t"[bc x]")

      test(m"the greedy clustering interpreter expands a cluster"):
        reading(greedyClustering, Flag('b'), t"-ab", t"x", t"y")
      . assert(_ == t"[x y]")

    suite(m"What a flag reads"):
      test(m"a valued flag reads one word"):
        reading(posix, limit, t"--limit", t"10", t"x")
      . assert(_ == t"[10]")

      test(m"a variadic flag reads every word up to the next flag"):
        reading(posix, files, t"--files", t"a", t"b", t"--fail-fast", t"c")
      . assert(_ == t"[a b]")

      test(m"a repeatable flag reads one word of each occurrence"):
        reading(posix, tag, t"--tag", t"a", t"x", t"--tag", t"b")
      . assert(_ == t"[a b]")

      test(m"a switch reads nothing of the words after it"):
        val topic = posix.interpret(Cli.arguments(List(t"--fail-fast", t"x")))
        posix.locate(topic, failFast, false).lay(t"absent"): words =>
          t"[${words.map(_()).join(t" ")}]"
      . assert(_ == t"[]")

    suite(m"Operands of a command"):
      import interpreters.posixInterpreter

      val Run = Subcommand(t"run")
      val FailFast = Switch(t"fail-fast")
      val Limit = Flag[Optional[Int]](t"limit")

      // The words of the arguments after `run` which are no flag's, once its flags are read.
      def terms(using cli: Cli): List[Text] = cli.arguments match
        case Run() :: rest =>
          FailFast() yet Limit() yet rest.operands.map(_())

        case _ =>
          Nil

      test(m"an operand after a switch is not the switch's value"):
        invoking(t"run", t"--fail-fast", t"Suite.test")(terms)
      . assert(_ == List(t"Suite.test"))

      test(m"an operand after a flag's value is not the flag's"):
        invoking(t"run", t"--limit", t"10", t"Suite.test")(terms)
      . assert(_ == List(t"Suite.test"))

      test(m"operands are found between flags, without the subcommand"):
        invoking(t"run", t"Lear", t"--fail-fast", t"Hamlet", t"--limit", t"10", t"Puck")(terms)
      . assert(_ == List(t"Lear", t"Hamlet", t"Puck"))

      test(m"a flag which a command has not read takes nothing"):
        invoking(t"run", t"--limit", t"10"):
          arguments.operands.map(_())
      . assert(_ == List(t"run", t"10"))

      test(m"a flag reads its value where an operand follows it"):
        invoking(t"--limit", t"10", t"Suite.test"):
          Flag[Optional[Int]](t"limit")().value
      . assert(_ == 10)

      // A type which reads its value only where it is given exactly one word, as the type of
      // `Flag#select` does: it read nothing while the operand was handed to it too.
      test(m"a type which reads exactly one word reads it before an operand"):
        given exact: Text is Interpretable =
          case List(value) => value()
          case _           => Unset

        invoking(t"--role", t"Fool", t"Suite.test"):
          Flag[Text](t"role")().value
      . assert(_ == t"Fool")

    suite(m"Repeatable flags"):
      test(m"a repeatable flag gathers every occurrence's operands, in order"):
        reading(posix, Flag(t"tag", repeatable = true), t"--tag", t"a", t"--tag", t"b")
      . assert(_ == t"[a b]")

      test(m"a flag that is not repeatable reads its first occurrence"):
        reading(posix, Flag(t"tag"), t"--tag", t"a", t"--tag", t"b")
      . assert(_ == t"[a]")

      test(m"a repeatable flag present once reads as before"):
        reading(posix, Flag(t"tag", repeatable = true), t"--tag", t"a")
      . assert(_ == t"[a]")

    suite(m"POSIX clustering interpreter"):
      test(m"`-abc` sets the flag `-a`"):
        reading(clustering, Flag('a'), t"-abc")
      . assert(_ == t"[]")

      test(m"`-abc` sets the flag `-b`"):
        reading(clustering, Flag('b'), t"-abc")
      . assert(_ == t"[]")

      test(m"`-abc` sets the flag `-c`"):
        reading(clustering, Flag('c'), t"-abc")
      . assert(_ == t"[]")

      test(m"`-abc` does not set a flag for an absent character"):
        reading(clustering, Flag('d'), t"-abc")
      . assert(_ == t"absent")

      test(m"an operand attaches to the last flag of a cluster"):
        reading(clustering, Flag('b'), t"-ab", t"x")
      . assert(_ == t"[x]")

      test(m"an operand does not attach to an earlier flag of a cluster"):
        reading(clustering, Flag('a'), t"-ab", t"x")
      . assert(_ == t"[]")

      test(m"an operand attaches to the last of three clustered flags"):
        reading(clustering, Flag('c'), t"-abc", t"x")
      . assert(_ == t"[x]")

      test(m"a two-character flag is not expanded"):
        reading(clustering, Flag('a'), t"-a")
      . assert(_ == t"[]")

      test(m"a two-character flag still takes its operand"):
        reading(clustering, Flag('a'), t"-a", t"x")
      . assert(_ == t"[x]")

      test(m"a long flag is not treated as a cluster"):
        reading(clustering, Flag("verbose"), t"--verbose")
      . assert(_ == t"[]")

      test(m"a long flag sets no per-character flags"):
        reading(clustering, Flag('v'), t"--verbose")
      . assert(_ == t"absent")

      // The occurrence count needs the parameters map, which the `Interpreter` surface
      // does not expose (`locate` seeks the first match); the given's `Topic` is known to
      // be `Commandline` by construction.
      test(m"`-vvv` records one occurrence of `-v` per character"):
        Universal.cast[Commandline](clustering.interpret(Cli.arguments(List(t"-vvv"))))
        . parameters.to[List].bind:
            (key, _) => if Flag('v', repeatable = true).matches(key) then List(key()) else Nil
      . assert(_ == List(t"-v", t"-v", t"-v"))

    // The same inputs under the non-clustering interpreter take the classic
    // `-ovalue` reading, so neither given can silently acquire the other's
    // behaviour.
    suite(m"POSIX interpreter"):
      test(m"`-abc` is the flag `-a` with operand `bc`"):
        reading(posix, Flag('a'), t"-abc")
      . assert(_ == t"[bc]")

      test(m"`-abc` does not set the flag `-b`"):
        reading(posix, Flag('b'), t"-abc")
      . assert(_ == t"absent")

      test(m"a following argument does not join the embedded operand"):
        reading(posix, Flag('a'), t"-abc", t"x")
      . assert(_ == t"[bc]")

      test(m"a two-character flag takes its operand as under clustering"):
        reading(posix, Flag('a'), t"-a", t"x")
      . assert(_ == t"[x]")

      test(m"a long flag reads identically under both interpreters"):
        reading(posix, Flag("verbose"), t"--verbose")
      . assert(_ == t"[]")

    suite(m"Switches"):
      test(m"a switch's topic takes no operand"):
        val switch = Switch(t"verbose", aliases = List('v'))
        summon[switch.Topic is Interpretable].operand
      . assert(_ == false)

      test(m"a switch is read from its alias"):
        reading(posix, Switch(t"verbose", aliases = List('v')), t"-v")
      . assert(_ == t"[]")

    suite(m"Executives"):
      test(m"a flag read under the direct executive is its value"):
        demilitarize:
          import executives.directExecutive
          import backstops.silentBackstop
          import interpreters.posixInterpreter
          import systems.javaBaseSystem

          def tool(args: List[Text]): Unit = application(args):
            val name: Optional[Text] = Flag(t"name", aliases = List('n'))()
            Exit.Ok
        . map(_.message)
      . assert(_.nil)

      test(m"a flag read in a completions prelude is not yet its value"):
        demilitarize:
          import executives.completionsExecutive
          import backstops.silentBackstop
          import interpreters.posixInterpreter
          import systems.javaBaseSystem

          def tool(args: List[Text]): Unit = application(args):
            val name: Optional[Text] = Flag(t"name", aliases = List('n'))()
            execute(Exit.Ok)
        . map(_.message)
      . assert(!_.nil)
