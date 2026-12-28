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
package superlunary

import java.nio.file as jnf

import ambience.*
import anthology.*
import anticipation.*
import contingency.*
import denominative.*
import digression.*
import distillate.*
import eucalyptus.*
import fulminate.*
import galilei.*
import gossamer.*
import hellenism.*
import jacinta.*
import nomenclature.*
import parasite.*
import prepositional.*
import rudiments.*
import serpentine.*
import symbolism.*
import vacuous.*

import errorDiagnostics.stackTracesDiagnostics
import logging.silentLogging
import pathInterfaces.pathOnLocal
import strategies.mitigation
import systems.javaBaseSystem
import threads.platformThreads
import workingDirectories.javaBaseWorkingDirectory

object LinkedRig:
  // The staging compiler names the class it makes, and puts it in the empty package, so what
  // calls it is there too. The entry point is compiled beside a stand-in for that class, since
  // the compiler will not read a class which has no TASTy, as the staging compiler's has none;
  // the stand-in is deleted before the program is linked, and the staged class is linked in its
  // place.
  private val standIn: Text =
    t"""|class `Generated$$Code$$From$$Quoted`:
        |  def apply(): Any = null
        |""".s.stripMargin.tt

// A rig whose staged code is compiled for a universe other than the JVM's and linked into one
// program, which a runtime with no JVM is given for each dispatch.
//
// A quote may name whatever the module it is written in may name. What the build has made for
// that universe is linked as the build made it, and the build's manifest says where that is;
// what it has not, the module's own definitions among it, is compiled for it here, from the
// TASTy the JVM's compiler left beside each class. That is the whole of what the compiler knew of a
// definition before it chose a platform to write it for, so nothing is typechecked again; and
// only what the linker finds the program to reach is compiled, so a definition which could not
// be linked there costs nothing until a quote calls it.
trait LinkedRig(using Classloader)(using counterparts: Counterparts) extends Rig:
  type Result[output] = output
  type Form = Text
  type Target = Path on Local
  type Transport = Json

  protected val scalac: Scalac[3.7, Toolchain.Universe.Classfile] =
    Scalac(List(scalacOptions.experimental))

  // The universe the staged code is compiled for, which the build's manifest knows by its
  // name, and what that universe is called where a failure is explained.
  protected type Emitted <: Toolchain.Universe
  protected def universe: Emitted
  protected def platform: Text

  // What the compiler is told so that it writes for that universe.
  protected def emitter(using Tactic[Rig.Error]): Toolchain.Universe.Emission[Emitted]

  // The class a line of the linker's names as one it was not given, if it names one.
  protected def absent(line: String): Optional[String]

  // The compiler which reads TASTy and writes for that universe.
  protected def recompiler: dotty.tools.dotc.Driver = dotty.tools.dotc.Main

  // How the program is linked, beyond what it is linked as.
  protected def settings: List[Toolchain.Setting] = Nil

  // The source of the program's entry point, an object `SuperlunaryMain` in the empty package,
  // which gives the form the values cross in to the staged function, and passes on the form of
  // its result. `Generated$Code$From$Quoted` is the class whose `apply` returns that function.
  protected def entry: Text

  // What the program is linked as, and the edges of a toolchain which can link it.
  protected def linkage(using Tactic[Rig.Error]): (Artifact, List[Toolchain.Edge])

  // The objects whose `main` the program starts with: the entry point, unless the runtime calls
  // what the program exports instead.
  protected def entryPoints: List[EntryPoint] = List(EntryPoint(fqcn"SuperlunaryMain"))

  // Where, under the directory the program is linked into, the runtime is to find it.
  protected def linked(directory: Path on Local): Path on Local

  // Classes compiled here from their TASTy are kept for as long as the rig is, since each quote
  // dispatched from one module is likely to reach the same few of them.
  private lazy val recompiled: jnf.Path =
    val directory = jnf.Files.createTempDirectory("superlunary").nn
    deleteOnShutdown(directory)
    directory

  // The TASTy files already compiled into `recompiled`, by their path under a classpath root.
  private var known: List[Text] = Nil

  private def counterpart(using Tactic[Rig.Error]): List[Text] =
    val entries = counterparts.classpath(universe.id)

    if !entries.nil then entries else
      abort:
        Rig.Error
          ( Rig.Error.Reason.Staging,
            m"the build has not made this module's dependencies for $platform" )

  // The JVM's own classpath, which has the TASTy of every definition a quote could name. It
  // comes after what the build made for the universe, so a definition which is in both is read as
  // it is there.
  private def native: List[Text] =
    LocalClasspath.of(classloader).entries.bind: entry =>
      entry.path.let(List(_)).or(Nil)

  private def separator: Text = java.io.File.pathSeparator.nn.tt

  override def arguments(using Tactic[Rig.Error]): List[Text] =
    val classpath: Text = (counterpart + native).join(separator)
    emitter.flags + List(t"-classpath", classpath) + counterparts.options
    + scalac.commandLineArguments

  // The TASTy which defines the class the linker names, as a path under a classpath root: that
  // of its top-level class, which is the name up to one of its `$`s.
  private def tasty(name: String): Optional[String] =
    val path = name.replace('.', '/').nn

    def recur(end: Int): Optional[String] =
      if end <= 0 then Unset else
        val candidate = path.substring(0, end).nn+".tasty"
        if classloader.java.getResource(candidate) != null then candidate
        else recur(path.lastIndexOf('$', end - 1))

    recur(path.length)

  // Compiles, for the universe, the classes whose TASTy is at `paths`; the classes they name in
  // turn are found by the next link.
  private def recompile(paths: List[Text], why: Text)(using Tactic[Rig.Error]): Unit =
    val sources = jnf.Files.createTempDirectory(recompiled, "tasty").nn

    val files: List[Text] = paths.map: path =>
      val file = sources.resolve(path.s).nn
      jnf.Files.createDirectories(file.getParent)
      val stream = classloader.java.getResourceAsStream(path.s).nn
      try jnf.Files.copy(stream, file) finally stream.close()
      Universal.toString(file).tt

    val output: Text = Universal.toString(recompiled).tt
    // What is written here is not read here: every definition is read from the TASTy the JVM
    // has, and a class compiled from TASTy is written without its own.
    val classpath: Text = (counterpart + native).join(separator)

    val options: List[Text] =
      emitter.flags + List(t"-from-tasty", t"-d", output, t"-classpath", classpath)
      + counterparts.options
      + files

    val reporter = dotty.tools.dotc.reporting.StoreReporter()
    var count: Int = 0
    options.each { option => count += 1 }
    val words: scala.Array[String] = new scala.Array[String](count)
    var index: Int = 0

    options.each: option =>
      words(index) = option.s
      index += 1

    recompiler.process(words, reporter)

    if reporter.hasErrors then
      var said: List[Text] = Nil
      reporter.allErrors.foreach { error => said ::= error.message.tt }
      val names: Text = paths.join(t", ")
      val errors: Text = said.reverse.join(t"; ")

      abort:
        Rig.Error
          ( Rig.Error.Reason.Staging,
            m"$names could not be compiled for $platform from TASTy: $errors; the linker wanted it because: $why" )

  def stage(out: Path on Local)(using Tactic[Rig.Error]): Path on Local = Universal.synchronized(this):
    // What the linker says is why a link failed, which the failure itself does not say.
    val reported: java.util.concurrent.ConcurrentLinkedQueue[Text] =
      java.util.concurrent.ConcurrentLinkedQueue()

    given linking: (Link.Event is Loggable) = new Loggable:
      type Self = Link.Event

      def log(level: Log.Level, timestamp: Long, event: => Link.Event): Unit =
        if level == Log.Level.Warn || level == Log.Level.Fail then event match
          case Link.Event.Message(message) => reported.add(message)
          case _                           => ()

    def said: List[Text] =
      var lines: List[Text] = Nil
      reported.forEach { line => lines ::= line.nn }
      lines.reverse

    // The TASTy of the classes the last link was without, which have not been compiled yet.
    def wanted: List[Text] =
      var paths: List[Text] = Nil

      said.each: line =>
        absent(line.s).let(tasty(_)).let: path =>
          if (known + paths).find(_ == path.tt).absent then paths ::= path.tt

      paths

    val (artifact, edges) = linkage
    val staged: Path on Local = (out / "staged").on[Local]
    val beside: Path on Local = (out / "entry").on[Local]
    jnf.Files.createDirectories(jnf.Path.of(beside.encode.s))
    val entries: List[Classpath.Entry.Directory | Classpath.Entry.Jar] = counterpart.map(entry(_))
    val classpath: LocalClasspath = LocalClasspath(entries*)

    // What was compiled here is last: a class the build has made for the universe is linked as the
    // build made it, whatever the linker found wanting in it.
    val reach: LocalClasspath =
      LocalClasspath
        ( ( List[Classpath.Entry.Directory | Classpath.Entry.Jar](Classpath.Directory(beside))
            + entries
            + List(Classpath.Entry.Directory(Universal.toString(recompiled).tt)) )* )

    def attempt(): Optional[Rig.Error] =
      reported.clear()

      recover:
        case error: Rig.Error => (error: Optional[Rig.Error])

      . protect:
          mitigate:
            case error: Link.Error =>
              // A linker which was stopped by an exception says nothing; the exception says why.
              val thrown: Message = error.reason match
                case Link.Error.Reason.Failed(trace) => m"${trace.className}: ${trace.message}"
                case _                               => m""

              val lines: Text = said.join(t"; ")
              Rig.Error(Rig.Error.Reason.Staging, m"${error.message}: $lines $thrown")
                ( using error.diagnostics )

            case error: Async.Error =>
              Rig.Error(Rig.Error.Reason.Staging, error.message)(using error.diagnostics)

          . protect:
              import probates.cancelProbate

              supervise:
                // A directory of its own: the linker deletes what it did not write there.
                Toolchain(edges).produce
                  ( Deliverable.Emission(staged, reach),
                    universe,
                    artifact,
                    (out / "linked").on[Local],
                    settings,
                    entryPoints )

              (Unset: Optional[Rig.Error])

    mitigate:
      case error: Async.Error    => Rig.Error(Rig.Error.Reason.Staging, error.message)(using error.diagnostics)
      case error: Compiler.Error => Rig.Error(Rig.Error.Reason.Staging, error.message)(using error.diagnostics)

    . protect:
        import probates.cancelProbate

        supervise:
          given Toolchain.Universe.Emission[Emitted] = emitter

          val process =
            Scalac[3.7](Nil).targeting[Emitted]
              (classpath)(Map(t"superlunary.scala" -> t"${LinkedRig.standIn}\n$entry"), beside)

          if process.complete() != Compiler.Result.Success then
            val notices: Text = process.notices.map(_.message).join(t"; ")

            abort:
              Rig.Error
                ( Rig.Error.Reason.Staging,
                  m"the entry point of the staged code could not be compiled: $notices" )

          List("class", "sjsir", "nir", "tasty").foreach: extension =>
            jnf.Files.deleteIfExists:
              jnf.Path.of(beside.encode.s, s"Generated$$Code$$From$$Quoted.$extension")

    // A link which fails for want of a class is tried again with that class, for as long as
    // each failure names one whose TASTy the JVM has, and which has not been compiled.
    def settle(): Unit =
      attempt().let: error =>
        val paths = wanted
        if paths.nil then abort(error) else
          recompile(paths, said.join(t"; "))
          known = known + paths
          settle()

    settle()
    linked((out / "linked").on[Local])

  // Runs a program which is given two files, reading the form the values cross in from the
  // first and writing the form its result crosses in to the second; `command` makes its command
  // line from them, and `program` is what it is called where its failure is explained. What it
  // prints is passed to this process's standard output as a stream of Java's, and not as the
  // descriptor the program would inherit: a host which has replaced that stream, to keep what
  // is printed apart from what it reads itself, has not replaced the descriptor.
  protected def exchange(input: Text, program: Text)(command: (Text, Text) => List[Text])
    ( using Tactic[Rig.Error] )
  :   Text =

    val sent = jnf.Files.createTempFile("superlunary", ".in").nn
    val returned = jnf.Files.createTempFile("superlunary", ".out").nn

    try
      jnf.Files.writeString(sent, input.s)
      val words: java.util.ArrayList[String] = java.util.ArrayList()

      command(Universal.toString(sent).tt, Universal.toString(returned).tt).each: word =>
        words.add(word.s)

      val process =
        try ProcessBuilder(words).start().nn catch case error: java.io.IOException =>
          abort(Rig.Error(Rig.Error.Reason.Invocation, m"$program could not be started"))

      val copy: Runnable = () =>
        try
          process.getInputStream.nn.transferTo(java.lang.System.out)
          java.lang.System.out.nn.flush()
        catch case _: java.io.IOException => ()

      val printed: Thread = Thread(copy)

      printed.start()
      val failure = String(process.getErrorStream.nn.readAllBytes().nn, "UTF-8").nn.tt
      val status: Int = process.waitFor()
      printed.join()
      val code: Text = java.lang.Integer.toString(status).nn.tt

      if status == 0 then jnf.Files.readString(returned).nn.tt else
        abort:
          Rig.Error
            ( Rig.Error.Reason.Invocation,
              m"$program exited with status $code: $failure" )

    finally
      jnf.Files.deleteIfExists(sent)
      jnf.Files.deleteIfExists(returned)

  private def entry(text: Text): Classpath.Entry.Directory | Classpath.Entry.Jar =
    if jnf.Files.isDirectory(jnf.Path.of(text.s)) then Classpath.Entry.Directory(text)
    else Classpath.Entry.Jar(text)
