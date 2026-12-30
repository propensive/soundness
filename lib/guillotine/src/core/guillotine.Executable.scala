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
package guillotine

import java.io as ji

import scala.annotation.targetName
import scala.caps
import scala.language.experimental.pureFunctions

import ambience.*
import anticipation.*
import aperture.*
import contingency.*
import fulminate.*
import gossamer.*
import kaleidoscope.*
import prepositional.*
import rudiments.*
import spectacular.*
import symbolism.+
import turbulence.*
import vacuous.*

sealed trait Executable:
  type Exec <: Label

  // Explicit `using` evidence instead of `raises`/`logs` sugar, and a fresh (`^`) result:
  // the freshly-minted `Job` capability cannot cross the nested context-function results the
  // sugar desugars to (the stacked-raises convention; see rep/DECISIONS.md).
  //
  // The process runs in the given working directory, with the given environment: exactly its
  // variables, where it can enumerate them, and otherwise the JVM's own.
  def fork[result]()(using working: WorkingDirectory, environment: Environment)
    ( using Tactic[Exec.Error], (Exec.Event is Loggable)^ )
  :   Job[Exec, result]^

  // Starts the process and leaves it to run beyond this one — a server of its own, say — holding
  // nothing of it but its pid: its input is the null device, and its output and errors are
  // discarded, or appended to `log`, whose parent directories are made. A `fork`ed child inherits
  // pipes nobody drains, and a server writing to them eventually blocks; a detached one cannot.
  // Its environment is the `Environment` in scope, so `environments.emptyEnvironment` with
  // `variables(…)` gives it exactly the variables named and nothing of this process's.
  def detach[path](log: path)
    ( using abstractable: path is Abstractable across Paths to Text )
    ( using working: WorkingDirectory, environment: Environment )
    ( using Tactic[Exec.Error], (Exec.Event is Loggable)^ )
  :   Pid

  // The same, with the output and errors discarded.
  def detach()(using working: WorkingDirectory, environment: Environment)
    ( using Tactic[Exec.Error], (Exec.Event is Loggable)^ )
  :   Pid

  // Real `using` clauses rather than the `raises`/`logs` sugar: a context-function result
  // would hide the `computable` parameter, which the separation checker rejects.
  def exec[result]()
    ( using computable:  (result is Computable)^,
            working:     WorkingDirectory,
            environment: Environment )
    ( using Tactic[Exec.Error], (Exec.Event is Loggable)^ )
  :   result =

    mitigate:
      case error: Truncation.Error => Exec.Error(failing)(using error.diagnostics)

    . protect(fork[result]().await())

  // The command whose failure is the executable's: for a pipeline, the last, whose output and
  // exit status speak for it.
  protected def failing: Command

  // Inline, so the context-function sugar never becomes a checked result type (which would
  // hide the `computable` parameter); the body is checked at each expansion site instead.
  inline def apply()
    ( using erased intelligible: Exec is Intelligible,
            working:             WorkingDirectory,
            environment:         Environment,
            computable:          (intelligible.Result is Computable)^ )
  :   intelligible.Result raises Exec.Error logs Exec.Event =

    exec[intelligible.Result]()


  def apply(command: Executable): Pipeline = command match
    case Pipeline(commands*) =>
      this match
        case Pipeline(commands2*) => Pipeline((commands + commands2)*)
        case command: Command     => Pipeline((commands + List(command))*)

    case command: Command =>
      this match
        case Pipeline(commands2*) => Pipeline((command +: commands2)*)
        case command2: Command    => Pipeline(command, command2)

  @targetName("pipeTo")
  infix def | (command: Executable): Pipeline = command(this)

object Command:
  private def formattedArguments(arguments: List[Text]): Text =
    arguments.map: (argument: Text) =>
      if argument.contains(t"\"") && !argument.contains(t"'") then t"""'$argument'"""
      else if argument.contains(t"'") && !argument.contains(t"\"") then t""""$argument""""
      else if argument.contains(t"'") && argument.contains(t"\"")
      then t""""${argument.sub(r"""\"""", t"\\\\\"")}""""
      else if argument.contains(t" ") || argument.contains(t"\t") || argument.contains(t"\\")
      then t"'$argument'"
      else argument

    . join(t" ")

  // Subtype-bounded, so that the type `sh"…"` expands to — a refinement of `Command`, not
  // `Command` itself — still finds this instance rather than falling through to `showable`.
  given inspectable: [command <: Command] => command is Inspectable = command =>
    val commandText: Text = formattedArguments(command.arguments.to(List))
    if commandText.contains(t"\"") then t"sh\"\"\"$commandText\"\"\"" else t"sh\"$commandText\""

  given showable: Command is Showable = command => formattedArguments(command.arguments.to(List))

  object OnTerminal:
    given showable: OnTerminal is Showable =
      terminal => t"${terminal.command.show} on ${terminal.width}×${terminal.height}"

    // A session with a command on a terminal lends its `Job` for the duration of the block, and
    // ends it, whether the block returns or throws: a child still running is hung up on, as it
    // would be when a real terminal closes, and the terminal itself is released.
    class Sessional
      ( using working:     WorkingDirectory,
              environment: Environment,
              tactic:      Tactic[Exec.Error],
              loggable:    (Exec.Event is Loggable)^ )
    extends aperture.Sessional:
      type Self = OnTerminal
      type Result = Job[Label]

      def session[result](target: OnTerminal)(lambda: (session: Result^) ?=> result): result =
        target.lend: job => lambda(using job)

    // Anchored here, so that summoning it needs no import. Its capture set is spelled out, as
    // tarantula's `WebDriver.Local.sessional` explains: an inferred one would freshen the
    // capabilities it was built from, and the `Result` refinement would not match at the use site.
    given sessional
    :   ( working:     WorkingDirectory,
          environment: Environment,
          tactic:      Tactic[Exec.Error],
          loggable:    (Exec.Event is Loggable)^ )
    =>  ( OnTerminal.Sessional^{tactic, loggable, caps.any} ) =

      OnTerminal.Sessional()

    // A `Job` running on a pseudo-terminal. Its output is everything the child writes to the
    // terminal, standard error included, as a terminal emulator would receive it; its input is
    // what is typed at the terminal; and it can be resized, which delivers `SIGWINCH` to the
    // child. A terminal has no end of input of its own, so a cooked-mode read is ended by typing
    // the end-of-file character, `^D`, rather than by closing the input.
    class Job[+exec <: Label] private[guillotine] (process: PtyProcess)
    extends guillotine.Job[exec, Exit](process):
      def resize(width: Int, height: Int): Unit = process.resize(width, height)

      // The terminal's line discipline, which can be changed while the command runs, as the
      // command itself would with `stty`.
      def mode: Termios = process.mode
      def mode_=(termios: Termios): Unit = process.mode = termios

  // A command to be run on a fresh pseudo-terminal of the given size, rather than on pipes, so
  // that it finds a terminal on its standard input, output and error, as it would if a person
  // typed it. It is not itself a terminal: each session, or each `exec`, allocates its own, with
  // `posix_openpt`, through the foreign function API, on Linux and macOS.
  case class OnTerminal private[guillotine]
    ( command: Command, width: Int, height: Int, termios: Optional[Termios] ):
    // Runs the command on its terminal to completion, as `Executable.exec` runs it on pipes.
    def exec[result]()
      ( using computable:  (result is Computable)^,
              working:     WorkingDirectory,
              environment: Environment )
      ( using Tactic[Exec.Error], (Exec.Event is Loggable)^ )
    :   result =

      lend: job =>
        mitigate:
          case error: Truncation.Error => Exec.Error(command)(using error.diagnostics)

        . protect(computable.compute(job))


    private[guillotine] def lend[result](lambda: OnTerminal.Job[Label] => result)
      ( using working: WorkingDirectory, environment: Environment )
      ( using Tactic[Exec.Error], (Exec.Event is Loggable)^ )
    :   result =

      val processBuilder = Command.builder(command.arguments.to(List))

      Log.info(Exec.Event.ProcessStart(command))

      val process =
        try PtyProcess(processBuilder, width, height, termios)
        catch case error: ji.IOException => abort(Exec.Error(command))

      try lambda(new OnTerminal.Job(process)) finally process.close()

  object Merged:
    given showable: Merged is Showable = merged => t"${merged.command.show} 2>&1"

  // A command whose errors are written to its standard output, each as the child wrote it, as
  // `2>&1` has a shell do. The two cannot be put back in order once they have been read from
  // two pipes, so they are one pipe from the start; the job's `stderr` is then empty.
  case class Merged private[guillotine](command: Command):
    def fork[result]()(using working: WorkingDirectory, environment: Environment)
      ( using Tactic[Exec.Error], (Exec.Event is Loggable)^ )
    :   Job[command.Exec, result]^ =

      val processBuilder = Command.builder(command.arguments.to(List))
      processBuilder.redirectErrorStream(true)

      Log.info(Exec.Event.ProcessStart(command))

      val process =
        try processBuilder.start().nn
        catch case error: ji.IOException => abort(Exec.Error(command))

      new Job(process)

    def exec[result]()
      ( using computable:  (result is Computable)^,
              working:     WorkingDirectory,
              environment: Environment )
      ( using Tactic[Exec.Error], (Exec.Event is Loggable)^ )
    :   result =

      mitigate:
        case error: Truncation.Error => Exec.Error(command)(using error.diagnostics)

      . protect(fork[result]().await())

  // A process builder for the arguments, in the working directory and with the environment. An
  // environment which can enumerate its variables replaces the JVM's in the child, and since the
  // JDK finds a command named without a directory on the JVM's own `PATH`, not the child's, such a
  // command is first looked up on the environment's `PATH`; one not found there is left to the
  // JDK.
  // The null device, for a detached process's input: what a shell gives a background job.
  private[guillotine] val nullDevice: ji.File =
    ji.File(if ji.File.separatorChar == '\\' then "NUL" else "/dev/null")

  // `builder`, reading from the null device and writing to `log` (appended; its parents made)
  // or to nowhere.
  private[guillotine] def detached(builder: ProcessBuilder, log: Optional[Text]): ProcessBuilder =
    builder.redirectInput(ProcessBuilder.Redirect.from(nullDevice))

    log.lay(builder.redirectOutput(ProcessBuilder.Redirect.to(nullDevice)).nn
        .redirectError(ProcessBuilder.Redirect.to(nullDevice)).nn): log =>
      val file: ji.File = ji.File(log.s)
      val parent: ji.File | Null = file.getParentFile
      if parent != null then parent.mkdirs()
      builder.redirectOutput(ProcessBuilder.Redirect.appendTo(file)).nn
      . redirectError(ProcessBuilder.Redirect.appendTo(file)).nn

  private[guillotine] def builder(arguments: List[Text])
    ( using working: WorkingDirectory, environment: Environment )
  :   ProcessBuilder =

    // The `java.util.List` overload, not the varargs one: a Java varargs splice of an array
    // value is rejected under separation checking.
    val javaArguments = java.util.ArrayList[String]()
    arguments.map(_.s).each(javaArguments.add(_))
    val processBuilder = ProcessBuilder(javaArguments)
    processBuilder.directory(ji.File(working.directory().s))

    environment.entries.let: entries =>
      if !javaArguments.isEmpty then javaArguments.set(0, locate(javaArguments.get(0).nn.tt).s)
      val variables = processBuilder.environment().nn
      variables.clear()
      entries.each: (name, value) => variables.put(name.s, value.s)

    processBuilder

  // The executable a command name refers to on the environment's `PATH`: the name itself if it
  // contains a directory, or if no directory on the `PATH` holds an executable of that name.
  private def locate(name: Text)(using environment: Environment): Text =
    if name.contains(t"/") || name.contains(t"\\") then name else
      val extensions: List[Text] =
        if ji.File.separatorChar == '\\'
        then List.prepend(environment.variable(t"PATHEXT").or(t".EXE").cut(t";"), t"")
        else List(t"")

      val candidates: List[ji.File] =
        environment.variable(t"PATH").or(t"").cut(ji.File.pathSeparator.nn.tt).bind: directory =>
          if directory == t"" then Nil
          else extensions.map: extension => ji.File(directory.s, t"$name$extension".s)

      val found: Optional[ji.File] = candidates.seek: file => file.isFile && file.canExecute
      found.lay(name)(_.getAbsolutePath.nn.tt)

case class Command(arguments: Text*) extends Executable:
  protected def failing: Command = this

  def detach[path](log: path)
    ( using abstractable: path is Abstractable across Paths to Text )
    ( using working: WorkingDirectory, environment: Environment )
    ( using Tactic[Exec.Error], (Exec.Event is Loggable)^ )
  :   Pid =

    detached(Command.detached(Command.builder(arguments.to(List)), abstractable.genericize(log)))

  def detach()(using working: WorkingDirectory, environment: Environment)
    ( using Tactic[Exec.Error], (Exec.Event is Loggable)^ )
  :   Pid =

    detached(Command.detached(Command.builder(arguments.to(List)), Unset))

  private def detached(processBuilder: ProcessBuilder)
    ( using Tactic[Exec.Error], (Exec.Event is Loggable)^ )
  :   Pid =

    Log.info(Exec.Event.ProcessStart(this))

    val process =
      try processBuilder.start().nn
      catch case error: ji.IOException => abort(Exec.Error(this))

    Pid(process.pid)

  def fork[result]()(using working: WorkingDirectory, environment: Environment)
    ( using Tactic[Exec.Error], (Exec.Event is Loggable)^ )
  :   Job[Exec, result]^ =

    val processBuilder = Command.builder(arguments.to(List))

    Log.info(Exec.Event.ProcessStart(this))

    // The JDK process starts inside the `try`; the `Job` capability is minted outside it
    // (a fresh result may not be created within a `try` expression).
    val process =
      try processBuilder.start().nn
      catch case errror: ji.IOException => abort(Exec.Error(this))

    new Job(process)


  // This command, to be run on a fresh pseudo-terminal of the given size rather than on pipes,
  // with the terminal's line discipline left as the system sets it unless a `Termios` is given.
  def pty(width: Int = 80, height: Int = 24, termios: Optional[Termios] = Unset)
  :   Command.OnTerminal =

    Command.OnTerminal(this, width, height, termios)

  // This command, with its errors written to its standard output.
  def merged: Command.Merged = Command.Merged(this)

  // The command as one line a POSIX shell parses back into these arguments: each is
  // single-quoted, and a single quote within one is written as `'\''` — the quote closed, a
  // backslash-escaped quote, the quote reopened — since nothing is escapable inside single
  // quotes.
  def escape: Text = arguments.map { argument => t"'${argument.sub(t"'", t"'\\''")}'" }.join(t" ")

object Pipeline:
  given communicable: Pipeline is Communicable =
    pipeline => m"${pipeline.commands.map(_.show).join(t" | ")}"

  // Subtype-bounded for the same reason as `Command.inspectable`, above.
  given inspectable: [pipeline <: Pipeline] => pipeline is Inspectable =
    _.commands.map(_.inspect).join(t" | ")

  given showable: Pipeline is Showable = _.commands.map(_.show).join(t" | ")

case class Pipeline(commands: Command*) extends Executable:
  protected def failing: Command = commands.last

  // The head reads the null device and the tail writes the log or nowhere; between them the
  // pipeline's own pipes, which `Pipelines.start` wires, and every stage's errors go with the
  // tail's.
  def detach[path](log: path)
    ( using abstractable: path is Abstractable across Paths to Text )
    ( using working: WorkingDirectory, environment: Environment )
    ( using Tactic[Exec.Error], (Exec.Event is Loggable)^ )
  :   Pid =

    detached(abstractable.genericize(log))

  def detach()(using working: WorkingDirectory, environment: Environment)
    ( using Tactic[Exec.Error], (Exec.Event is Loggable)^ )
  :   Pid =

    detached(Unset)

  private def detached(log: Optional[Text])
    ( using working: WorkingDirectory, environment: Environment )
    ( using Tactic[Exec.Error], (Exec.Event is Loggable)^ )
  :   Pid =

    val processBuilders = commands.map(_.arguments.to(List)).map(Command.builder(_))

    processBuilders.each: builder =>
      Command.detached(builder, log).redirectInput(ProcessBuilder.Redirect.PIPE)

    processBuilders.head.redirectInput(ProcessBuilder.Redirect.from(Command.nullDevice))
    Log.info(Exec.Event.PipelineStart(commands.to(List)))
    val pipeline = Pipelines.start(processBuilders)
    Pid(pipeline.last.pid)

  def fork[result]()(using working: WorkingDirectory, environment: Environment)
    ( using Tactic[Exec.Error], (Exec.Event is Loggable)^ )
  :   Job[Exec, result]^ =

    val processBuilders = commands.map(_.arguments.to(List)).map(Command.builder(_))

    Log.info(Exec.Event.PipelineStart(commands.to(List)))

    val pipeline = Pipelines.start(processBuilders)

    // The tail speaks for the pipeline — its output and its exit status are the pipeline's — but
    // input is written to the head: `Pipelines.start` wires every later process's standard input
    // to its predecessor's output (on the JVM, `startPipeline` replaces it with a stream that
    // throws on any write).
    new Job[Exec, result](pipeline.last, pipeline.head)
