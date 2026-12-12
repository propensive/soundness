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


import ambience.*
import anticipation.*
import contingency.*
import denominative.*
import distillate.*
import escapade.*
import eucalyptus.*
import fulminate.*
import gossamer.*
import gossamer.collationComparable
import gossamer.collations.codepointCollation
import guillotine.*
import prepositional.*
import rudiments.*
import spectacular.*
import turbulence.*
import vacuous.*
import denominative.dysasymptotics.linearSize
import rudiments.sortingAlgorithms.timsort
import murmuration.to

// The block returns any `Termination` — a `Status` object, an `Exit`, or a union of them —
// and its `result` type, kept precise (rather than widened by lubbing to `Status`) by the
// `Precise` bound, is the union of the types of every termination it can return. `Admissible`
// reifies the statuses in that union, and they are recorded on the `Cli` even in completion
// mode — where the block itself is never run — so that a help-tree probe can discover them for
// documentation.
// `scala.Precise`, not the `Precise` which `-Yimports:proscenium` supplies: the prelude's
// `export scala.Precise` yields a distinct alias symbol which the compiler's union-widening
// suppression does not recognise, so the bound would silently do nothing and the union of
// statuses would be widened to `Status` (soundness#1811).
def execute[result <: Termination: scala.Precise]
  ( block: (erased effectful: Effectful) ?=> Invocation ?=> result )
  ( using cli: Cli )
  ( using admissible: result is Status.Admissible )
:   Execution to result =

  val statuses = admissible.statuses
  cli.record(statuses)

  cli.absolve match
    case completion: Completion => Execution.of[result](Exit.Ok, statuses)

    case invocation: Invocation =>
      // The guard for required flags: every `require()` or `validate()` call in the pure
      // section accrued its missing flag or decode fault on the invocation, so they can all be
      // reported together, and the block — within which a `Requisite` unwraps unconditionally —
      // is never run. Exit status 2, by the usage-error convention.
      val missing = invocation.missingRequisites
      val invalid = invocation.faults

      if missing.nil && invalid.nil
      then Execution.of[result](block(using !!)(using invocation).exit, statuses)
      else
        given Stdio = invocation.stdio

        if !missing.nil then
          Err.println(t"The following required options were not specified:")
          missing.each: flag => Err.println(t"  ${Flag.serialize(flag.name)}")

        if !invalid.nil then
          Err.println(t"The following options were given invalid values:")

          invalid.each: (flag, message) => Err.println(t"  ${Flag.serialize(flag.name)}: $message")

        Execution.of[result](Exit.Fail(2), statuses)

def explain(explanation: (Optional[Text] aka "prior") ?=> Optional[Text])(using cli: Cli): Unit =
  cli.explain(explanation(using Unset.aka["prior"]))

// Everything one run of the application's pure portion, at one argument prefix, reveals about
// its interface.
case class Probe
  ( suggestions: List[Suggestion],
    flags:       List[Flag],
    globals:     Set[Flag],
    required:    Set[Flag],
    operands:    Map[Flag, Text],
    statuses:    List[Status],
    variables:   List[Text] )

// Build a structured `Help` tree for an application by re-running its pure portion in
// tab-completion mode with synthesized argument prefixes. In completion mode `execute` does no
// IO, so the block runs harmlessly; each run discovers the subcommands and flags reachable at
// one prefix, and the driver descends into every non-hidden subcommand to build the tree.
def helpTree
  ( command:          Text,
    environment:      Environment,
    workingDirectory: WorkingDirectory,
    stdio:            Stdio,
    login:            Login )
  ( block: Cli ?=> Execution )
  ( using interpreter: Interpreter )
:   Help =

  def probe(prefix: List[Text]): Probe =
    val focus = prefix.size
    // one empty word joins the few a command line has
    import denominative.dysasymptotics.linearEdit
    val textArguments = prefix :+ t""
    val synthesized = Cli.arguments(textArguments, focus, Unset, Prim)

    // A recording view of the environment: every variable the application reads while its
    // structure is being probed is noted, so that the variables it consults can be documented
    // without being listed by hand. Only reads made before the `execute` block are seen, since
    // that block is not run in completion mode.
    val variables: Register.Shared[Text, Unit] = Register.Shared()

    val recording: Environment = name =>
      variables(_(name) = ())
      environment.variable(name)

    val completion =
      Completion
        ( synthesized,
          synthesized,
          recording,
          workingDirectory,
          Shell.Zsh,
          focus,
          Unset,
          stdio,
          t"",
          Prim,
          login )

    block(using completion)

    Probe
      ( completion.cursorSuggestions,
        completion.flags(_.keys).to[List],
        completion.globalFlags(_.snapshot()),
        completion.requiredFlags(_.snapshot()),
        completion.operandNames(_.snapshot()),
        completion.statuses(_.keys),
        variables(_.keys) )

  def build
    ( prefix:      List[Text],
      command:     Text,
      description: Optional[Text | Teletype],
      group:       Optional[CommandGroup],
      seen:        Set[List[Text]],
      inherited:   Set[Flag] )
  :   Help =

    if seen.has(prefix) then Help(command, description, Nil, Nil, group) else
      val Probe(suggestions, flags, globals, required, operands, statuses, variables) =
        probe(prefix)

      // Flags already attributed to an ancestor re-register at every deeper prefix, since each
      // probe re-runs the whole program; they belong to the ancestor, so drop them here.
      val ownFlags = flags.filter(!inherited.has(_))

      val parameters = ownFlags.map: flag =>
        Help.Param
          ( Flag.serialize(flag.name),
            flag.aliases.map(Flag.serialize(_)),
            flag.description,
            flag.repeatable,
            globals.has(flag),
            operands.at(flag),
            required.has(flag) )

      val pool = Set.thaw(inherited)
      flags.each(pool.put(_))
      val known = Set.freeze(pool)

      // Deduplicated by `core` — the native `distinct` compares whole elements — keeping the
      // first occurrence of each; the fold accumulates in reverse, hence the `reverse`.
      val distinctSuggestions: List[Suggestion] =
        suggestions.fold(Nil: List[Suggestion]): (seen, suggestion) =>
          if seen.exists(_.core == suggestion.core) then seen else suggestion :: seen

      // the prefixes on the path from the root, shared by every subcommand below it
      val seen2 =
        import denominative.dysasymptotics.linearEdit
        seen :+ prefix

      val children =
        distinctSuggestions.reverse.bind: suggestion =>
          // a subcommand's path is as short as the command tree is deep
          import denominative.dysasymptotics.linearEdit
          val childPrefix = prefix :+ suggestion.core

          // An operand *value* (a filename, a `select` option) is offered at the cursor exactly
          // as a subcommand is, but it is not part of the command's interface: descending into
          // it would document whatever the machine currently holds as though it were syntax.
          if suggestion.hidden || suggestion.incomplete || suggestion.operand then Nil
          else
            List
              ( build
                  ( childPrefix,
                    suggestion.core,
                    suggestion.description,
                    suggestion.group,
                    seen2,
                    known ) )

      Help
        ( command,
          description,
          parameters,
          children.order(_.command),
          group,
          statuses,
          variables )

  build(Nil, command, Unset, Unset, Set(), Set())

package executives:
  given completionsExecutive: (backstop: Backstop)
  =>  ( CompletionsExecutive^{parasite.threads} ) =

    CompletionsExecutive()

  // A named class rather than an anonymous given instance, so that it can declare its use of
  // the global `threads`, under which `{admin} await` supervises.
  class CompletionsExecutive(using backstop: Backstop) extends Executive uses parasite.threads:
    type Interface = Cli
    type Return = Execution
    type Permit = Speculative


    def invocation
      ( arguments:        List[Text],
        environment:      Environment,
        workingDirectory: WorkingDirectory,
        stdio:            Stdio,
        entrypoint:       Entrypoint^,
        login:            Login )
      ( using interpreter: Interpreter )
    :   Cli =

      arguments match
        case
          t"{completions}" :: t"powershell" :: As.Int(cursor) :: _ :: tty ::
            t"--" ::
            rawLine ::
            Nil =>

          val parts0 = rawLine.cut(t" ")
          // one empty word joins the few a command line has
          import denominative.dysasymptotics.linearEdit
          val parts = if cursor > rawLine.length then parts0 :+ t"" else parts0
          // A single documented stdlib view: locating the cursor's word needs a running scan
          // and then several already-guarded positional reads over its result.
          val wordStarts = parts.stdlib.scanLeft(0){ (pos, w) => pos + w.length + 1 }.init
          val wordIdx = wordStarts.lastIndexWhere(_ <= cursor).max(0)
          val posInWord = cursor - wordStarts(wordIdx)
          val focus = (wordIdx - 1).max(0)

          // Deconstructed rather than counted: a tail exists exactly when two elements do.
          val restParts = parts match
            case _ :: (rest @ (_ :: _)) => rest
            case _                      => List(t"")

          val tab = Completions.tab(tty, Completions.Tab(arguments, focus, cursor))

          Completion
            ( Cli.arguments(arguments, focus, posInWord, tab),
              Cli.arguments(restParts, focus, posInWord, tab),
              environment,
              workingDirectory,
              Shell.Powershell,
              focus,
              posInWord,
              stdio,
              tty,
              tab,
              login )

        case
          t"{completions}" :: shellName :: As.Int(focus0) :: As.Int(position0) :: tty ::
            t"--" ::
            command ::
            rest =>

            val shell = shellName match
              case t"zsh"        => Shell.Zsh
              case t"fish"       => Shell.Fish
              case t"powershell" => Shell.Powershell
              case _             => Shell.Bash

            val focus1 =
              if shell == Shell.Bash && rest.last == t"=" then focus0 + 1 else focus0

            def read(todo: List[Text], flag: Boolean, done: List[Text]): List[Text] =
              todo.absolve match
                case Nil                                 => done.reverse
                case t"=" :: tail if shell == Shell.Bash => read(tail, false, done)

                case head :: tail =>
                  read(tail, head.starts(t"--"), head :: done)

            val rest2 = read(rest, false, Nil)

            val focus = focus1 - (if shell == Shell.Zsh then 2 else 1)

            val position = if shell == Shell.Bash then Unset else position0
            val tab = Completions.tab(tty, Completions.Tab(arguments, focus, position0))
            val equalses = rest.keep(focus0).count(_ == t"=")
            val focus2 = focus - (if shell == Shell.Bash then equalses else 0)

            Completion
              ( Cli.arguments(arguments, focus2, position, tab),
                Cli.arguments(rest2, focus2, position, tab),
                environment,
                workingDirectory,
                shell,
                focus2,
                position,
                stdio,
                tty,
                tab,
                login )

        case t"{admin}" :: command :: Nil =>
          given Stdio = stdio

          command match
            case t"pid"      => Out.println(Process().pid.value.show) yet Exit.Ok
            case t"kill"     => java.lang.System.exit(0) yet Exit.Ok
            case t"shutdown" => entrypoint.retire() yet Exit.Ok

            case t"await" =>
              Cli.prepare()
              import parasite.threads.platformThreads
              import parasite.probates.cancelProbate
              safely(parasite.supervise(Cli.await())).or(Nil).map(Out.println(_))
              Exit.Ok

            case t"install" =>
              given entrypoint0: (Entrypoint^{entrypoint}) = entrypoint
              given Environment = environment
              given WorkingDirectory = workingDirectory
              import systems.javaBaseSystem
              import errorDiagnostics.stackTracesDiagnostics
              import logging.silentLogging
              Out.println(Completions.ensure(force = true).join(t"\n"))
              Exit.Ok

            case _ =>
              Exit.Fail(1)

          Invocation
            ( Cli.arguments(arguments),
              environment,
              workingDirectory,
              stdio,
              false,
              login )

        case other =>
          Invocation
            ( Cli.arguments(arguments),
              environment,
              workingDirectory,
              stdio,
              true,
              login )


    def process(cli: Cli)(execution: Cli ?=> Execution): Exit = cli.absolve match
      case completion: Completion =>
        given Stdio = completion.stdio
        completion.serialize.each(Out.println(_))
        Cli.done()
        Exit.Ok

      case invocation: Invocation =>
        given Stdio = invocation.stdio

        insulate(execution(using invocation).exitStatus)(backstop.handle(_)(using invocation.stdio))


    override def help
      ( command:          Text,
        environment:      Environment,
        workingDirectory: WorkingDirectory,
        stdio:            Stdio,
        login:            Login )
      ( block: Cli ?=> Execution )
      ( using interpreter: Interpreter )
    :   Optional[Help] =

      helpTree(command, environment, workingDirectory, stdio, login)(block)
