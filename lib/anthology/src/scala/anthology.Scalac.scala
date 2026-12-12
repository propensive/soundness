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
package anthology

import java.nio.file as jnf

import scala.annotation.targetName
import scala.caps
import scala.language.adhocExtensions
import scala.util.control as suc

import dotty.tools.dotc as dtd
import dotty.tools.dotc.core as dtdc
import dotty.tools.dotc.interfaces as dtdi
import dotty.tools.dotc.util as dtdu
import dotty.tools.io as dtio

import ambience.*
import anticipation.*
import aperture.*
import contingency.*
import digression.*
import distillate.*
import gossamer.*
import hellenism.*
import nomenclature.n
import parasite.*, Async.nominative
import prepositional.*
import rudiments.*
import serpentine.*
import spectacular.*
import symbolism.*
import anthology.Toolchain.Universe
import murmuration.to

object Scalac:
  type Versions = 3.0 | 3.1 | 3.2 | 3.3 | 3.4 | 3.5 | 3.6 | 3.7 | 3.8 | 3.9

  case class Option[-version <: Versions](flags: Text*)

  private val mutex: Mutex = Mutex()
  // [synchronized] object-level mutable compiler instance
  @scala.caps.unsafe.untrackedCaptures
  private var Scala3: dtd.Compiler = new dtd.Compiler()

  def refresh(): Unit = mutex { Scala3 = new dtd.Compiler() }
  def compiler(): dtd.Compiler = Scala3

  // The version of the embedded compiler, as it reports itself: `3.9.0-p16` for the fork.
  def version: Text = dtd.config.Properties.versionNumberString.tt

  // Preserves the single-type-argument call form, `Scalac[3.6](options)`, which targets the
  // classfile universe.
  @targetName("applyClassfile")
  def apply[version <: Versions](options: List[Option[version]])
  :   Scalac[version, Universe.Classfile] =

    new Scalac(options)

  object Setup:
    given sessional: [version <: Versions, universe <: Universe]
    =>  ( system:   System,
          emission: Universe.Emission[universe],
          tactic:   Tactic[Compiler.Error],
          loggable: (Compiler.Event is Loggable)^ )
    =>  ( Sessional[version, universe]^{tactic, loggable, scala.caps.any} ) =

      Sessional()

  // A compiler configuration bound to a classpath: the target of a warm compiler session,
  // `scalac.on(classpath).session`, which retains the classpath's loaded symbol table
  // across the session's compiles.
  case class Setup[version <: Versions, universe <: Universe]
    ( scalac: Scalac[version, universe], classpath: LocalClasspath )

  // ScalacSession → Scalac.Session
  object Session:
    // A session's front end, as it stands: its compiler, the base context whose symbol table
    // the session has loaded and added to, and the classpath and options it was opened with.
    // It is for a tool that types sources in the session without compiling them — harlequin's
    // `highlighting.sessionScala` — and so sees what the session's compiles have defined, and
    // pays for none of the loading again. These are the compiler's own values, which capture
    // checking does not track: they are good only on the session's thread, and only until its
    // next crash (which replaces them), so a caller takes a `frontend` afresh for each use.
    case class Frontend
      ( compiler:  dtd.Compiler,
        context:   dtdc.Contexts.Context,
        classpath: Text,
        options:   List[Text] )

    // The process of a compile within a session. Compilation output is kept in memory (the
    // session's front-end names no output directory): `classfiles` exposes the emitted
    // artifacts, and `save` materializes them under a directory, only if the caller wants
    // them on disk. Since session compiles run synchronously, the result is already complete
    // by the time the process is returned.
    class Process private[anthology] (output: dtio.AbstractFile)
    extends Compiler.Process(Scalac.version):
      // Every artifact the compile emitted — classfiles, TASTy, `.sjsir`, `.nir` — keyed by
      // its location on the classpath this output constitutes. Empty if the compile failed
      // before the back-end ran.
      def classfiles: Map[Path on Classpath, Data] =
        def walk(dir: dtio.AbstractFile, prefix: Text): scala.List[(Path on Classpath, Data)] =
          dir.iterator.toList.flatMap: file =>
            // Scala 3.10's `VirtualDirectory.fileNamed` gives the file it creates its whole path
            // as its name (`<session output>/pkg/Name.class`), where 3.9 gave it `Name.class`;
            // the walk supplies the package prefix, so only the last segment is wanted.
            val leaf: String = file.name.substring(file.name.lastIndexOf('/') + 1).nn
            val name: Text = leaf.tt
            val path: Text = t"$prefix/$name"

            if file.isDirectory then walk(file, path)
            // The compiler emits names which are valid classpath elements, so decoding
            // cannot fail; the bytes are fresh from `toByteArray`, so no writer is retained.
            else
              scala.List
                ( (unsafely(path.as[Path on Classpath]), Array.unsafeFrozen(file.toByteArray)) )

        walk(output, t"").to(Map)

      def save[path: Abstractable across Paths to Text](directory: path): Unit =
        val root = jnf.Paths.get(directory.generic.s).nn

        classfiles.each: (path, data) =>
          // The classpath root renders as empty text, so `encode` is already the
          // `directory`-relative form, `pkg/Name.class`.
          val target = root.resolve(path.encode.s).nn
          jnf.Files.createDirectories(target.getParent.nn)
          // `Files.write` only reads its array argument.
          jnf.Files.write(target, Array.unsafeJvm(data))
          ()

  // A warm compiler session: one base context (whose symbol table persists from run to run,
  // as in the REPL) and one `Compiler`, reused across compiles. `compile` is an `update`
  // method and its process borrows the session, so separation checking serializes compiles;
  // runs are synchronous on the caller's thread because dotc pins a context base to the
  // thread of its first run (`Run.compileUnits`'s `checkSingleThreaded`).
  //
  // Two limitations follow from the REPL-style retained symbol table: redefining a top-level
  // name compiled earlier in the same session is unsupported (distinct source and class
  // names per compile, as a REPL generates, are safe); and a macro defined by one compile
  // loads at its next use from the *classpath*, not the retained symbols, so callers wanting
  // same-session macro expansion must `save` to a directory on the session's classpath.
  class Session private[anthology] (classpath: Text, options: List[Text])
    ( using loggable: (Compiler.Event is Loggable)^, tactic: Tactic[Compiler.Error] )
  extends caps.ExclusiveCapability, caps.Stateful:

    // The trailing empty argument stops the driver from treating an argument list with no
    // source files as a request to print usage and bail out.
    private val arguments: List[Text] = List(t"-classpath", classpath) + options + List(t"")

    private val driver: ScalacDriver = ScalacDriver()

    // [field-purity] dotty compiler/context var held untracked in session
    @scala.caps.unsafe.untrackedCaptures
    private var compiler: dtd.Compiler = new dtd.Compiler()

    // [field-purity]
    @scala.caps.unsafe.untrackedCaptures
    private var baseContext: dtdc.Contexts.Context =
      driver.baseContext(arguments).getOrElse(abort(Compiler.Error()))

    // After a crash the whole warm state is rebuilt together: replacing only the compiler
    // would restart its run ids against a context whose denotation validity periods already
    // used them.
    private update def rebuild(): Unit =
      compiler = new dtd.Compiler()
      baseContext = driver.baseContext(arguments).getOrElse(abort(Compiler.Error()))

    def frontend: Scalac.Session.Frontend =
      Scalac.Session.Frontend(compiler, baseContext, classpath, options)

    update def compile(sources: Map[Text, Text]): Scalac.Session.Process^{this, caps.any} =
      val output = dtio.virtualDirectory("<session output>")
      val process = Scalac.Session.Process(output)
      val reporter = processReporter(process)

      val context =
        baseContext.fresh
        . setReporter(reporter)
        . setCompilerCallback(new dtdi.CompilerCallback {})
        . setProgressCallback(progressCallback(process))

      context.setSetting(context.settings.outputDir, output)

      // stdlib bridge: `run.compileSources` takes a stdlib `List`.
      val sourceFiles: scala.collection.immutable.List[dtdu.SourceFile] =
        sources.to[List].map: (name, content) => dtdu.SourceFile.virtual(name.s, content.s)
        . stdlib

      try
        given dtdc.Contexts.Context = context

        compiler.newRun.tap: run =>
          run.compileSources(sourceFiles)
          if !reporter.hasErrors then driver.finishRun(compiler, run)

        process.put
          ( if reporter.hasErrors then Compiler.Result.Failure else Compiler.Result.Success )

      catch case suc.NonFatal(error) =>
        process.put(Compiler.Result.Crash(error.stackTrace))
        rebuild()

      process

  // A named instance class rather than an anonymous given: an anonymous subclass would
  // freshen the capability types in its inferred `Result` member.
  class Sessional[version <: Scalac.Versions, universe <: Universe]
    ( using system:   System,
            emission: Universe.Emission[universe],
            tactic:   Tactic[Compiler.Error],
            loggable: (Compiler.Event is Loggable)^ )
  extends aperture.Sessional:
    type Self = Scalac.Setup[version, universe]

    // A fresh capability (`^`, not `^{caps.any}`): each `session` call's handle is its own
    // existential, so returning it (or anything capturing it) from the block is a level
    // violation the capture checker rejects.
    type Result = Scalac.Session^

    def session[result](target: Self)(lambda: (session: Result) ?=> result): result =
      // Nothing OS-level needs tearing down when the scope ends: the warm context is only
      // memory, reclaimed with the handle, which capture checking confines to the block.
      lambda
        ( using Scalac.Session
                  ( target.classpath(), emission.flags + target.scalac.commandLineArguments ) )

case class Scalac[release <: Scalac.Versions, universe <: Universe] private
  ( options: List[Scalac.Option[release]] ):

  def commandLineArguments: List[Text] = options.bind(_.flags)
  def version: Text = Scalac.version

  def targeting[universe2 <: Universe]: Scalac[release, universe2] = new Scalac(options)

  def on(classpath: LocalClasspath): Scalac.Setup[release, universe] =
    Scalac.Setup(this, classpath)


  def apply
    ( classpath: LocalClasspath )
    [ path: Abstractable across Paths to Text ]
    ( sources: Map[Text, Text], out: path )
    ( using System, Monitor, Probate, Universe.Emission[universe] )
    ( using Tactic[Compiler.Error], (Compiler.Event is Loggable)^ )
  :   Compiler.Process =

    val scalacProcess: Compiler.Process = Compiler.Process(version)
    val reporter = processReporter(scalacProcess)

    val arguments: List[Text] =
      summon[Universe.Emission[universe]].flags +
        List(t"-d", out.generic, t"-classpath", classpath()) +
        commandLineArguments +
        List(t"")

    val driver = ScalacDriver()
    val currentContext = driver.baseContext(arguments).get

    given context: dtdc.Contexts.Context = currentContext.fresh.pipe: context =>
      context
      . setReporter(reporter)
      . setCompilerCallback(new dtdi.CompilerCallback {})
      . setProgressCallback(progressCallback(scalacProcess))

    // stdlib bridge: `run.compileSources` takes a stdlib `List`.
    val sourceFiles: scala.collection.immutable.List[dtdu.SourceFile] =
      sources.to[List].map: (name, content) => dtdu.SourceFile.virtual(name.s, content.s)
      . stdlib

    scalacProcess.put:
      // The compilation context retains the reporter, and the reporter its logger, so the task
      // owns the context and reads the reporter through it. Ascribed to its fresh form: inferred
      // from the `given`, the owned type would name the `given` itself.
      (context: dtdc.Contexts.Context^).transfer(n"scalac"): (context, _, _) ?=>
        // dotty's API takes a pure `Context`; this one is the task's own, so the assertion is
        // about the API's signature, not about aliasing.
        // [transfer] task-owned context passed to dotty's pure-Context API
        given dtdc.Contexts.Context = scala.caps.unsafe.unsafeAssumePure(context())

        try
          val run = Scalac.compiler().newRun
          run.compileSources(sourceFiles)

          if !summon[dtdc.Contexts.Context].reporter.hasErrors
          then driver.finishRun(Scalac.Scala3, run)

          scalacProcess.put
            ( if summon[dtdc.Contexts.Context].reporter.hasErrors then Compiler.Result.Failure
              else Compiler.Result.Success )

        catch case suc.NonFatal(error) =>
          scalacProcess.put(Compiler.Result.Crash(error.stackTrace))
          Scalac.refresh()

    scalacProcess
