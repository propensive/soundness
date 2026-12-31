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

import java.lang.reflect as jlr
import java.nio.file as jnf
import java.util.function as juf

import scala.annotation.targetName
import scala.caps
import scala.language.adhocExtensions

import dotty.tools.dotc as dtd
import dotty.tools.dotc.core as dtdc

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
import symbolism.*
import vacuous.*
import anthology.Toolchain.Universe
import murmuration.to

object Scalac:
  type Versions = 3.0 | 3.1 | 3.2 | 3.3 | 3.4 | 3.5 | 3.6 | 3.7 | 3.8 | 3.9

  case class Option[-version <: Versions](flags: Text*)

  // The compiler which every compilation that is not part of a session shares, when the
  // compiler is the one in Anthology's own classloader (`Loading.Shared`).
  def refresh(): Unit = anthology.driver.Driver.refresh()
  def compiler(): dtd.Compiler = anthology.driver.Driver.shared

  // The version of the embedded compiler, as it reports itself: `3.9.0-p16` for the fork.
  def version: Text = anthology.driver.Driver.version.tt

  // Which classloader the compiler runs in. The compiler finds the macros a compilation
  // expands, and the plugins it is given, through a classloader whose parent is its own, and a
  // parent is asked first: so a class which is both in the compiler's classloader and on the
  // classpath being compiled is taken from the former. A tool which is made of the libraries it
  // compiles would then run its own copy of a macro, and not the one it has just compiled
  // (#2854). So the compiler has a classloader of its own, which holds the compiler and the
  // Scala library and nothing else of the tool.
  //
  // The choice is contextual, and with nothing in scope it is `Own`. A tool which has the
  // compiler's jars, and would sooner load them than the classes it holds, makes a
  // `Loading(classloader)` for each compiler it uses, and keeps it: the compiler's classes are
  // loaded once for each, and what the JVM has learnt of them is lost with it. A tool which
  // must share the compiler's own values, as typechecked highlighting does a session's front
  // end, chooses `Shared`.
  //
  // `Shared` buys that at the cost `Own` was made to avoid: a macro is then linked against the
  // tool's copies of the libraries it uses. A tool which must read trees and must not lend its
  // libraries to macros — one which answers an editor, say — loads the compiler in layers
  // (`layered`):
  //
  //     the compiler and the standard library     <- a macro's loader has this for its parent
  //           ^
  //           | parent
  //     the tool's analysis: code which reads trees, with the libraries it needs
  //           :
  //           : bytes only
  //     the tool
  //
  // The analysis is defined beneath the compiler's classloader, so the compiler's classes are
  // its own and it may read whatever a session holds. A macro's classloader is beside it, with
  // the same parent, and sees none of the analysis's libraries. The tool is apart from both,
  // and asks the analysis in bytes.
  object Loading:
    given own: Loading = Own

    // The compiler's own packages, with the driver's: the compiler and the two libraries it is
    // built on, the interface sbt drives it through, and ASM. A program's classes need not be
    // in jars which tell these apart, so they are chosen by name.
    private val packages: List[Text] =
      List(t"anthology.driver", t"scala", t"dotty", t"xsbti", t"org.objectweb.asm")

    // Where the compiler and the library read their versions.
    private val resources: List[Text] = List(t"compiler.properties", t"library.properties")

    private def constructor(classloader: Classloader): jlr.Constructor[?] =
      val driver: Class[?] = classloader.java.loadClass("anthology.driver.Driver").nn
      driver.getDeclaredConstructor().nn

    private def instantiate(constructor: jlr.Constructor[?]): ScalacChannel =
      ScalacChannel(Universal.cast[ScalacChannel.Function](constructor.newInstance()), Unset)

    // The interactive driver of the classloader a driver is in, and one of them made, with the
    // analysis it is to ask, if there is one.
    private def interactor(classloader: ClassLoader): jlr.Constructor[?] =
      val driver: Class[?] = classloader.loadClass("anthology.driver.Interactive").nn
      driver.getDeclaredConstructor(classOf[Object]).nn

    private def interact(constructor: jlr.Constructor[?], analysis: Object | Null)
    :   InteractiveChannel =

      InteractiveChannel
        ( Universal.cast[InteractiveChannel.Function](constructor.newInstance(analysis)), Unset )

    // A classloader the driver cannot be linked in, or a class the compiler needs and its
    // classloader does not have, is a compiler which cannot be used.
    private inline def linked[result](inline block: result)(using Tactic[Compiler.Error])
    :   result =

      try block catch
        case error: LinkageError                 => abort(Compiler.Error())
        case error: ReflectiveOperationException => abort(Compiler.Error())

    // `classloader` holds the compiler to drive, with the Scala library it needs, and need
    // hold nothing else: a classpath of the compiler's own jars, over the platform's
    // classloader, is enough. It is the compiler Anthology was itself compiled against, or
    // one whose internals are the same, since what drives it is Anthology's own driver,
    // defined afresh in a classloader beneath this one. A classloader the driver cannot be
    // linked in is an error here, where it is chosen, and not at the first compilation.
    def apply(classloader: Classloader)(using Tactic[Compiler.Error]): Loading =
      linked:
        val driver =
          constructor
            ( Classloader[anthology.driver.Driver]
              . transplant(List(t"anthology.driver"), classloader) )

        new Supplied(driver, instantiate(driver).version)

    // The compiler in two layers: `Own`'s compiler, and beneath it a classloader of the
    // tool's analysis. `analysis` is the classpath of the code which reads trees, with the
    // libraries it needs, and `entry` the name of a class on it which extends
    // `anthology.driver.Analysis` and has a constructor of no parameters. One is made for each
    // session opened under this loading, and `Scalac.Session#analyse` asks it.
    //
    // The compiler's classloader is asked first, so the compiler, the Scala library and
    // `anthology.driver` are the compiler's whatever the classpath holds under those names: the
    // classpath may be the tool's own JAR, if the tool is one JAR, and its classes are then
    // defined a second time, linked against this compiler. An entry which is not on the
    // classpath, or is no `Analysis`, is an error here, where it is chosen.
    def layered(analysis: Classpath, entry: Text)(using Tactic[Compiler.Error]): Loading =
      linked:
        val beneath: Classloader =
          analysis.classloader(Classloader.Delegation.Deferential, Own.classloader)

        val reader: Class[?] = beneath.java.loadClass(entry.s).nn

        if !classOf[juf.BiFunction[?, ?, ?]].isAssignableFrom(reader) then abort(Compiler.Error())
        new Layered(reader.getDeclaredConstructor().nn)

    // The compiler Anthology is linked against, defined afresh, with its driver, in a
    // classloader whose parent is the platform's: a copy of the compiler which shares nothing
    // with the tool but the JDK. It is made when it is first needed, once.
    object Own extends Loading:
      private[anthology] lazy val classloader: Classloader =
        Classloader[anthology.driver.Driver]
        . transplant(packages, hellenism.classloaders.platformClassloader, resources)

      private[anthology] lazy val driver: jlr.Constructor[?] = constructor(classloader)

      private[anthology] lazy val interactive: jlr.Constructor[?] =
        interactor(classloader.java)

      def version: Text = Scalac.version

      private[anthology] def channel()(using Tactic[Compiler.Error]): ScalacChannel =
        linked(instantiate(driver))

      private[anthology] def interactive()(using Tactic[Compiler.Error]): InteractiveChannel =
        linked(interact(interactive, null))

    // The compiler Anthology is linked against, as it is, in Anthology's own classloader. Its
    // macros and plugins are found in the tool before they are found on the classpath. Only a
    // session opened under it has a front end.
    object Shared extends Loading:
      def version: Text = Scalac.version

      private[anthology] def channel()(using Tactic[Compiler.Error]): ScalacChannel =
        val driver = new anthology.driver.Driver()
        ScalacChannel(driver, driver)

      private[anthology] def interactive()(using Tactic[Compiler.Error]): InteractiveChannel =
        val driver = new anthology.driver.Interactive(null)
        InteractiveChannel(driver, driver)

    private final class Supplied(driver: jlr.Constructor[?], val version: Text) extends Loading:
      private[anthology] def channel()(using Tactic[Compiler.Error]): ScalacChannel =
        linked(instantiate(driver))

      // The interactive driver is of the driver's own classloader. A compiler it cannot be
      // linked against, one which keeps no run's outcome, cannot be used for a session.
      private[anthology] def interactive()(using Tactic[Compiler.Error]): InteractiveChannel =
        linked(interact(interactor(driver.getDeclaringClass.nn.getClassLoader.nn), null))

    // `Own`'s compiler, with an analysis of the tool's made for each driver.
    private final class Layered(reader: jlr.Constructor[?]) extends Loading:
      def version: Text = Scalac.version

      private[anthology] def channel()(using Tactic[Compiler.Error]): ScalacChannel =
        linked:
          ScalacChannel
            ( Universal.cast[ScalacChannel.Function](Own.driver.newInstance()),
              Unset,
              Universal.cast[juf.BiFunction[Object, Object, Object]](reader.newInstance()) )

      private[anthology] def interactive()(using Tactic[Compiler.Error]): InteractiveChannel =
        linked(interact(Own.interactive, Universal.cast[Object](reader.newInstance())))

  sealed trait Loading:
    def version: Text
    private[anthology] def channel()(using Tactic[Compiler.Error]): ScalacChannel
    private[anthology] def interactive()(using Tactic[Compiler.Error]): InteractiveChannel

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
          loggable: (Compiler.Event is Loggable)^,
          loading:  Loading )
    =>  ( Sessional[version, universe]^{tactic, loggable, scala.caps.any} ) =

      Sessional()

  // A compiler configuration bound to a classpath: the target of a warm compiler session,
  // `scalac.on(classpath).session`, which retains the classpath's loaded symbol table
  // across the session's compiles.
  case class Setup[version <: Versions, universe <: Universe]
    ( scalac: Scalac[version, universe], classpath: LocalClasspath ):

    // The target of an interactive session, `scalac.on(classpath).interactive(sources).session`:
    // `sources` are the sources of the module being edited, by name, each with its text if it
    // is open in an editor, and without if it is a file to be read from disk when another
    // source refers to what it defines.
    def interactive(sources: Map[Text, Optional[Text]])
    :   Scalac.Interactive.Setup[version, universe] =

      Scalac.Interactive.Setup(scalac, classpath, sources, Scalac.Interactive.unheard, false)

    // As `interactive`, for a session whose analysis has things to say which it was not asked
    // (`anthology.driver.Interactive#tell`): `heard` is given each of them, as bytes whose
    // meaning is the tool's. It is called on the session's thread, or any other the analysis
    // has, while the tool's own threads are about something else: so it is a pure function,
    // which holds no capability, and does no more than hand what it hears to something which
    // may be read from another thread, such as a queue.
    def interactive(sources: Map[Text, Optional[Text]], heard: Data -> Unit)
    :   Scalac.Interactive.Setup[version, universe] =

      Scalac.Interactive.Setup(scalac, classpath, sources, heard, false)

  // ScalacSession → Scalac.Session
  object Session:
    // A session's front end, as it stands: its compiler, the base context whose symbol table
    // the session has loaded and added to, and the classpath and options it was opened with.
    // It is for a tool that types sources in the session without compiling them — harlequin's
    // `highlighting.sessionScala` — and so sees what the session's compiles have defined, and
    // pays for none of the loading again. These are the compiler's own values, which capture
    // checking does not track: they are good only on the session's thread, and only until its
    // next crash (which replaces them), so a caller takes a `frontend` afresh for each use.
    // They are of the classes Anthology is linked against, so there is a front end only for a
    // session whose compiler is in Anthology's own classloader (`Loading.Shared`).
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
    class Process private[anthology] (version: Text, channel: ScalacChannel)
    extends Compiler.Process(version):
      // Every artifact the compile emitted — classfiles, TASTy, `.sjsir`, `.nir` — keyed by
      // its location on the classpath this output constitutes. Empty if the compile failed
      // before the back-end ran.
      def classfiles: Map[Path on Classpath, Data] =
        // The compiler emits names which are valid classpath elements, so decoding cannot
        // fail.
        channel.emitted.map: classfile =>
          (unsafely(classfile.path.as[Path on Classpath]), classfile.content)

        . to[Map]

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
    ( using loggable: (Compiler.Event is Loggable)^,
            tactic:   Tactic[Compiler.Error],
            loading:  Loading )
  extends caps.ExclusiveCapability, caps.Stateful:

    // The trailing empty argument stops the driver from treating an argument list with no
    // source files as a request to print usage and bail out.
    private val arguments: List[Text] = List(t"-classpath", classpath) + options + List(t"")

    // The warm state, a compiler and the base context its runs add to, is the driver's own,
    // and the driver rebuilds the two together after a crash.
    private val channel: ScalacChannel = loading.channel()

    Log.info(Compiler.Event.Running(arguments))
    if !channel.open(arguments, warm = true) then abort(Compiler.Error())

    def frontend: Scalac.Session.Frontend =
      channel.local.lay(abort(Compiler.Error())): driver =>
        Scalac.Session.Frontend(driver.compiler, driver.context, classpath, options)

    // Asks the tool's analysis about the session as it stands, and gives its answer: both are
    // bytes, whose meaning is the tool's. There is an analysis only for a session whose
    // compiler is loaded in layers (`Loading.layered`). It runs on the caller's thread, as a
    // compilation does, and what it throws is thrown through the call.
    update def analyse(request: Data): Data = channel.analyse(request)

    update def compile(sources: Map[Text, Text]): Scalac.Session.Process^{this, caps.any} =
      val process = Scalac.Session.Process(loading.version, channel)

      try
        process.put
          ( if channel.run(sources, ScalacChannel.listener(process)) then Compiler.Result.Failure
            else Compiler.Result.Success )

      catch case error: Throwable => process.crash(error)

      process

  object Interactive:
    // How a run ended: with what the compiler reported of the source, if it finished, in
    // which case the session has the source as it was typed; stopped by a `Canceller`; or
    // failed, with what the compiler said of why. Unless it finished, the session has the
    // source as it was before.
    enum Outcome derives Discernible:
      case Finished(notices: List[Compiler.Notice])
      case Cancelled
      case Failed(message: Text)

    // What stops the run in progress. It is a value apart from the session, and no capability:
    // the thread which reads an editor's next edit holds it, while another's `typecheck` has
    // the session.
    final class Canceller private[anthology] (channel: InteractiveChannel):
      // Whether a run was in progress, or about to begin, and has been told to stop.
      def cancel(): Boolean = channel.cancel()

    // What hands the tool's analysis a request which it does not answer. Like the canceller, it
    // is a value apart from the session, and no capability: a thread may post while another's
    // `typecheck` has the session, and neither waits for the other. What the analysis has to
    // say of the request, then or later, it tells what the session was opened with to hear it.
    // There is an analysis only for a session whose compiler is loaded in layers
    // (`Loading.layered`), and what it throws is thrown through the call.
    final class Poster private[anthology] (channel: InteractiveChannel):
      def post(request: Data): Unit = channel.post(request)

    // What hears a session which was opened with nothing to hear its analysis.
    private[anthology] val unheard: Data -> Unit = message => ()

    object Setup:
      given sessional: [version <: Versions, universe <: Universe]
      =>  ( system:   System,
            emission: Universe.Emission[universe],
            tactic:   Tactic[Compiler.Error],
            loggable: (Compiler.Event is Loggable)^,
            loading:  Loading )
      =>  ( Sessional[version, universe]^{tactic, loggable, scala.caps.any} ) =

        Sessional()

    case class Setup[version <: Versions, universe <: Universe]
      ( scalac:    Scalac[version, universe],
        classpath: LocalClasspath,
        sources:   Map[Text, Optional[Text]],
        heard:     Data -> Unit,
        pickling:  Boolean ):

      // The target of a session which also makes the TASTy of each source it types, for
      // `Scalac.Interactive#tasty`: `scalac.on(classpath).interactive(sources).pickled.session`.
      // A run of it goes on past the typer, as a compilation does, as far as its pickler, so it
      // takes longer, and reports what those phases report as well.
      def pickled: Setup[version, universe] = copy(pickling = true)

    // A named instance class, as `Scalac.Sessional` is.
    class Sessional[version <: Versions, universe <: Universe]
      ( using system:   System,
              emission: Universe.Emission[universe],
              tactic:   Tactic[Compiler.Error],
              loggable: (Compiler.Event is Loggable)^,
              loading:  Loading )
    extends aperture.Sessional:
      type Self = Setup[version, universe]
      type Result = Scalac.Interactive

      // The session has a thread of its own, which is ended with the block.
      def session[result](target: Self)(lambda: (session: Result^) ?=> result): result =
        val session: Scalac.Interactive^ =
          Scalac.Interactive
            ( target.classpath(),
              emission.flags + target.scalac.commandLineArguments,
              target.sources,
              target.heard,
              target.pickling )

        try lambda(using session) finally session.shut()

  // An interactive session: a compiler which is kept, for a module which is being edited, and
  // types one source at a time. It keeps the typed tree of each source it has typed, so a
  // source is typed against the others as they were last typed, and a source of the module
  // which has not been typed is read from disk when another refers to what it defines. Nothing
  // is emitted: the compiler stops when a source is typed.
  //
  // The compiler has a thread of its own, with a stack deep enough to type on, and `typecheck`
  // waits for it. A run is stopped from another thread through the `canceller`, and then, or if
  // it fails, the session has the source as it was. `parse` does not wait for a run.
  //
  // What reads the typed trees is the tool's analysis, of a compiler loaded in layers
  // (`Loading.layered`), which `analyse` asks; or, where the compiler is in Anthology's own
  // classloader (`Loading.Shared`), the tool itself, through the `driver`. `analyse` waits for
  // the session's thread, and so for a run which is in progress; a request sent through the
  // `poster` waits for nothing, and what the analysis has to say, of that or of anything else
  // it was not asked, is given to `heard`.
  class Interactive private[anthology]
    ( classpath: Text,
      options:   List[Text],
      sources:   Map[Text, Optional[Text]],
      heard:     Data -> Unit,
      pickling:  Boolean )
    ( using loggable: (Compiler.Event is Loggable)^,
            tactic:   Tactic[Compiler.Error],
            loading:  Loading )
  extends caps.ExclusiveCapability, caps.Stateful:

    private val arguments: List[Text] = List(t"-classpath", classpath) + options
    private val channel: InteractiveChannel = loading.interactive()

    Log.info(Compiler.Event.Running(arguments))

    private val opened: Boolean =
      channel.open
        ( arguments, sources.to[List].map(InteractiveChannel.Source(_, _)), heard, pickling )

    if !opened then abort(Compiler.Error())

    // What another thread holds to stop a run of this session.
    val canceller: Scalac.Interactive.Canceller = Scalac.Interactive.Canceller(channel)

    // What another thread holds to send this session's analysis a request without waiting.
    val poster: Scalac.Interactive.Poster = Scalac.Interactive.Poster(channel)

    // What the parser reports of `text`, as the source `name`. Nothing is typed and nothing is
    // kept, and it does not wait for a run which is in progress.
    def parse(name: Text, text: Text): List[Compiler.Notice] = channel.parse(name, text)

    // Types `text` as the source `name`, against the module's other sources as they were last
    // typed, or as they are on disk.
    update def typecheck(name: Text, text: Text): Scalac.Interactive.Outcome =
      channel.typecheck(name, text)

    // Forgets the source `name` as it was last typed. A source which is a file is typed again
    // as it is on disk, which is what the other sources then see of it, and the outcome is
    // that run's; a source which is no file is forgotten, and there is no run.
    update def close(name: Text): Optional[Scalac.Interactive.Outcome] = channel.close(name)

    // Asks the tool's analysis about the session as it stands, on the session's thread, and
    // gives its answer: both are bytes, whose meaning is the tool's. There is an analysis only
    // for a session whose compiler is loaded in layers (`Loading.layered`), and what it throws
    // is thrown through the call.
    update def analyse(request: Data): Data = channel.ask(request)

    // The TASTy of the source `name` as it was last typed, by the binary name of each top-level
    // class it defines, which is the name of the file a compilation would write it to: what
    // the source defines, to be read without the compiler. It is nothing for a source no run
    // has finished for, and empty for one whose run reported an error, or in a session which
    // was not opened `pickled`. Like `analyse`, it waits for the session's thread.
    update def tasty(name: Text): Optional[Map[Text, Data]] = channel.tasty(name)

    // The session's driver, whose methods give the compiler's own values: the typed tree of a
    // source, a text parsed, a tree typed at a place. It is of the classes Anthology is linked
    // against, so there is one only for a session whose compiler is in Anthology's own
    // classloader (`Loading.Shared`).
    def driver: anthology.driver.Interactive =
      channel.local.lay(abort(Compiler.Error()))(identity)

    private[anthology] def shut(): Unit = channel.shut()

  // A named instance class rather than an anonymous given: an anonymous subclass would
  // freshen the capability types in its inferred `Result` member.
  class Sessional[version <: Scalac.Versions, universe <: Universe]
    ( using system:   System,
            emission: Universe.Emission[universe],
            tactic:   Tactic[Compiler.Error],
            loggable: (Compiler.Event is Loggable)^,
            loading:  Scalac.Loading )
  extends aperture.Sessional:
    type Self = Scalac.Setup[version, universe]

    // A fresh capability (`^`, not `^{caps.any}`): each `session` call's handle is its own
    // existential, so returning it (or anything capturing it) from the block is a level
    // violation the capture checker rejects.
    type Result = Scalac.Session

    def session[result](target: Self)(lambda: (session: Result^) ?=> result): result =
      // Nothing OS-level needs tearing down when the scope ends: the warm context is only
      // memory, reclaimed with the handle, which capture checking confines to the block.
      lambda
        ( using Scalac.Session
                  ( target.classpath(), emission.flags + target.scalac.commandLineArguments ) )

case class Scalac[release <: Scalac.Versions, universe <: Universe] private
  ( options: List[Scalac.Option[release]] ):

  def commandLineArguments: List[Text] = options.bind(_.flags)

  // The version of the compiler this would compile with, which the contextual `Loading` decides.
  def version(using loading: Scalac.Loading): Text = loading.version

  def targeting[universe2 <: Universe]: Scalac[release, universe2] = new Scalac(options)

  def on(classpath: LocalClasspath): Scalac.Setup[release, universe] =
    Scalac.Setup(this, classpath)


  def apply
    ( classpath: LocalClasspath )
    [ path: Abstractable across Paths to Text ]
    ( sources: Map[Text, Text], out: path )
    ( using System, Monitor, Probate, Universe.Emission[universe] )
    ( using Tactic[Compiler.Error], (Compiler.Event is Loggable)^, Scalac.Loading )
  :   Compiler.Process =

    val scalacProcess: Compiler.Process = Compiler.Process(version)

    val arguments: List[Text] =
      summon[Universe.Emission[universe]].flags +
        List(t"-d", out.generic, t"-classpath", classpath()) +
        commandLineArguments +
        List(t"")

    // The arguments are processed here, on the caller's thread, so that a compiler which will
    // not accept them is an error of this call.
    val channel: ScalacChannel = summon[Scalac.Loading].channel()
    Log.info(Compiler.Event.Running(arguments))
    if !channel.open(arguments, warm = false) then abort(Compiler.Error())

    scalacProcess.put:
      // The listener retains the logger, so the task owns the listener and the compiler reports
      // through it from the task's thread.
      (ScalacChannel.listener(scalacProcess): juf.Function[Object, Object]^)
      . transfer(n"scalac"): (listener, _, _) ?=>
        try
          val failed = channel.run(sources, listener())

          scalacProcess.put
            ( if failed then Compiler.Result.Failure else Compiler.Result.Success )

        catch case error: Throwable => scalacProcess.crash(error)

    scalacProcess
