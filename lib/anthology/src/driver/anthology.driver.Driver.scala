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
package anthology.driver

import java.util.function as juf

import dotty.tools.dotc as dtd
import dotty.tools.dotc.core.Contexts.Context
import dotty.tools.dotc.interfaces as dtdi
import dotty.tools.dotc.reporting.*
import dotty.tools.dotc.sbt.interfaces as dtdsi
import dotty.tools.dotc.util.SourceFile
import dotty.tools.io as dtio

// What drives the Scala compiler for `anthology.Scalac`. It is written against the compiler,
// the Scala library and the JDK alone, and everything which enters or leaves it is a `Pojo` in
// Austronesian's layout (a string, a boxed primitive, a `byte[]`, or an `Object[]` of those)
// or a JDK function over them. So its classes can be defined in whichever classloader holds
// the compiler to be driven, where they are linked against that
// compiler and share no class with the tool which calls them; and a compiler in a classloader
// of its own takes its macros and its plugins from the classpath it is given, not from the
// tool (#2854).
//
// A driver serves one compilation, or one warm session of them. It is opened with the
// compiler's arguments, which makes the base context and loads the classpath's symbol table,
// and then run with sources:
//
//     ["Version", []]                          -> the compiler's version
//     ["Open", [[argument, ...], warm]]        -> whether the arguments were accepted
//     ["Run", [[[name, content], ...]]]        -> whether an error was reported
//     ["Emitted", []]                          -> [[path, bytes], ...], of a warm driver
//
// A driver which is not warm compiles with the one compiler its classloader shares, and writes
// where its arguments say. A warm one keeps a compiler and a context of its own from run to
// run, as the REPL does, and keeps each run's output in memory. While it runs, a driver sends
// each diagnostic and each change in progress to the function it was called with, and is told
// in reply whether to go on:
//
//     ["Noticed", [level, file, message, [span], [markup], [code], [related, ...], [edit, ...]]]
//
// where a span is `[line, column, line, column]`, a related place is `[file, [span], message]`,
// and an edit is `[fix, title, file, span, replacement]`: the edits of one fix have its number,
// counted from zero, and its title.
//     ["Progressed", [percentage, stage]]
//     ["Polled", []]
//
// A crash of the compiler is thrown through the call, once the compiler is replaced.
object Driver:
  private var compiler0: dtd.Compiler = new dtd.Compiler()

  // The compiler every driver which is not warm, in this classloader, compiles with.
  def shared: dtd.Compiler = compiler0
  def refresh(): Unit = Universal.synchronized(this) { compiler0 = new dtd.Compiler() }

  // As the compiler reports itself: `3.9.0-p16` for the fork.
  def version: String = dtd.config.Properties.versionNumberString

  private val polled: Array[Object] = Array[Object]("Polled", new Array[Object](0))
  private def some(value: Object): Array[Object] = Array[Object](value)
  private val none: Array[Object] = new Array[Object](0)
  private def box(value: Int): Object = Integer.valueOf(value).nn

class Driver()
extends dtd.Driver, juf.BiFunction[Object, juf.Function[Object, Object], Object]:
  private var arguments: Array[String] = new Array[String](0)
  private var warm: Boolean = false
  private var own: dtd.Compiler | Null = null
  private var base: Context | Null = null
  private var output: dtio.AbstractFile | Null = null

  // A warm driver's compiler, and the base context whose symbol table its runs have added to.
  // They are the compiler's own values, of use only to code which is linked against the same
  // compiler as this is: a tool which types sources in a session without compiling them.
  def compiler: dtd.Compiler = own.nn
  def context: Context = base.nn

  def apply(request: Object | Null, signal: juf.Function[Object, Object] | Null): Object =
    request match
      case Array("Version", _) =>
        Driver.version

      case Array("Open", Array(arguments: Array[Object] @unchecked, warm: java.lang.Boolean)) =>
        this.arguments = arguments.map(Universal.cast[String](_))
        this.warm = warm.booleanValue
        java.lang.Boolean.valueOf(rebuild()).nn

      case Array("Run", Array(sources: Array[Object] @unchecked)) =>
        java.lang.Boolean.valueOf(run(sources, signal.nn)).nn

      case Array("Emitted", _) =>
        emitted()

      case _ =>
        throw IllegalArgumentException("anthology: a request the compiler driver does not know")

  // `setup` processes the arguments into a fresh context and loads the classpath's symbol
  // table. After a crash the whole warm state is rebuilt together: replacing only the compiler
  // would restart its run ids against a context whose denotation validity periods already
  // used them.
  private def rebuild(): Boolean =
    if warm then own = new dtd.Compiler()

    setup(arguments, initCtx.fresh) match
      case Some((_, context)) => base = context; true
      case None               => false

  private def run(sources: Array[Object], signal: juf.Function[Object, Object]): Boolean =
    val reporter = Relay(signal)

    // The reporter is set here, after `setup` has run, and the order matters: under
    // `-Zsemantic-diagnostics`, `setup` installs a reporter of its own which prints XML to the
    // console, and the last one set is the one which reports (#2855, propensive/proscala#141).
    // `Main.process` sets its caller's reporter first, and so loses it.
    val context =
      base.nn.fresh
      . setReporter(reporter)
      . setCompilerCallback(new dtdi.CompilerCallback {})
      . setProgressCallback(Progress(signal))

    if warm then
      val directory = dtio.virtualDirectory("<session output>")
      output = directory
      context.setSetting(context.settings.outputDir, directory)

    val files: List[SourceFile] =
      sources.toList.map:
        case Array(name: String, content: String) => SourceFile.virtual(name, content)
        case _                                    => throw IllegalArgumentException("source")

    val compiler: dtd.Compiler = if warm then own.nn else Driver.shared

    try
      given Context = context
      val run = compiler.newRun
      run.compileSources(files)
      if !reporter.hasErrors then finish(compiler, run)
      reporter.hasErrors

    // Whatever ended the run, a fatal error included, may have left the compiler part-way
    // through it: the next run has a new one.
    catch case error: Throwable =>
      if warm then rebuild() else Driver.refresh()
      throw error

  // Every artifact the last run of a warm driver emitted (classfiles, TASTy, `.sjsir`, `.nir`)
  // with its path from the root of the output: none, if the run failed before the back end.
  private def emitted(): Array[Object] =
    def walk(directory: dtio.AbstractFile, prefix: String): List[Object] =
      directory.iterator.toList.flatMap: file =>
        // Scala 3.10's `VirtualDirectory.fileNamed` gives the file it creates its whole path
        // as its name (`<session output>/pkg/Name.class`), where 3.9 gave it `Name.class`;
        // the walk supplies the package prefix, so only the last segment is wanted.
        val name: String = file.name.substring(file.name.lastIndexOf('/') + 1).nn
        val path: String = prefix+"/"+name

        if file.isDirectory then walk(file, path) else List(Array[Object](path, file.toByteArray))

    val directory = output
    if directory == null then new Array[Object](0) else walk(directory, "").toArray

  // Relays each diagnostic. The message with its semantic markup, and the bolt code, are
  // not part of the compiler's public interface to a diagnostic, so they are read here, where
  // the diagnostic's own class is known, and sent as strings.
  private class Relay(signal: juf.Function[Object, Object])
  extends Reporter, UniqueMessagePositions, HideNonSensicalMessages:
    def doReport(diagnostic: Diagnostic)(using Context): Unit =
      val position = diagnostic.position.orElse(null)

      // The source's `path` is the name it was given, whole; its `name` is only the part after
      // the last slash, which two sources of one compilation may share.
      val file: String = if position == null then "unknown" else position.source.nn.path.nn

      val span: Array[Object] =
        if position == null then Driver.none else
          Driver.some
            ( Array[Object]
                ( Driver.box(position.startLine), Driver.box(position.startColumn),
                  Driver.box(position.endLine), Driver.box(position.endColumn) ) )

      // Under `-Zsemantic-diagnostics`, the raw message carries in-band semantic markers,
      // which the `message` accessor strips.
      val raw: String = diagnostic.msg.message
      val markup: Array[Object] = if raw.indexOf('') >= 0 then Driver.some(raw) else Driver.none

      signal.apply
        ( Array[Object]
            ( "Noticed",
              Array[Object]
                ( Driver.box(diagnostic.level), file, diagnostic.message, span, markup,
                  code(diagnostic), related(diagnostic), fixes(diagnostic) ) ) )

    private def extent(position: dtdi.SourcePosition): Array[Object] =
      Array[Object]
        ( Driver.box(position.startLine), Driver.box(position.startColumn),
          Driver.box(position.endLine), Driver.box(position.endColumn) )

    // The other places a diagnostic concerns: where the name it could not make sense of was
    // defined, say. A compiler from before diagnostics had them has no method to ask.
    private def related(diagnostic: Diagnostic): Array[Object] =
      try
        val places = diagnostic.diagnosticRelatedInformation.nn

        Array.tabulate[Object](places.size): index =>
          val place = places.get(index).nn
          val position = place.position.nn
          val source = position.source

          Array[Object]
            ( if source == null then "unknown" else source.path.nn,
              if source == null then Driver.none else Driver.some(extent(position)),
              place.message.nn )
      catch case _: LinkageError => Driver.none

    // The edits which the compiler says would mend what it reports, each with the number and
    // the title of the fix it is part of. An edit with no place in a source is left out, since
    // it could not be made; and a message which fails to say what its actions are has none.
    private def fixes(diagnostic: Diagnostic)(using Context): Array[Object] =
      try
        diagnostic.msg.actions.zipWithIndex.flatMap: (action, index) =>
          action.patches.filter(_.srcPos.exists).map: patch =>
            Array[Object]
              ( Driver.box(index), action.title, patch.srcPos.source.path.nn,
                extent(patch.srcPos), patch.replacement )

        . toArray[Object]
      catch
        case _: LinkageError => Driver.none
        case _: Exception    => Driver.none

    // Under `-Zbolt-codes`, Proscala gives an error or a warning a bolt code, which it writes
    // in the heading of its own report rather than in the message. A compiler which is not
    // Proscala has no `BoltCodes` to ask.
    private def code(diagnostic: Diagnostic)(using Context): Array[Object] =
      try
        if !BoltCodes.enabled || !BoltCodes.applies(diagnostic.level, diagnostic.msg)
        then Driver.none
        else Driver.some(BoltCodes.code(diagnostic.msg))
      catch case _: LinkageError => Driver.none

  // Relays progress as a whole percentage, when it has changed, and asks at every step
  // whether the compilation is still wanted.
  private class Progress(signal: juf.Function[Object, Object]) extends dtdsi.ProgressCallback:
    private var last: Int = -1

    // The compiler cancels its callback when `progress` answers that the run is not wanted,
    // and asks the callback before each step whether it was cancelled. The interface's own
    // `cancel` does nothing and its `isCancelled` is always false, so a callback which does
    // not keep the answer never stops a run. It is asked from whichever thread compiles.
    @volatile private var cancelled: Boolean = false

    override def cancel(): Unit = cancelled = true
    override def isCancelled(): Boolean = cancelled

    override def informUnitStarting(stage: String | Null, unit: dtd.CompilationUnit | Null)
    :   Unit =

      ()

    override def progress
      ( current: Int, total: Int, currentStage: String | Null, nextStage: String | Null )
    :   Boolean =

      val percentage = (100.0*current/total).toInt

      val message: Array[Object] =
        if percentage <= last then Driver.polled else
          last = percentage
          val stage: String = if currentStage == null then "null" else currentStage
          Array[Object]("Progressed", Array[Object](Driver.box(percentage), stage))

      signal.apply(message) == java.lang.Boolean.TRUE
