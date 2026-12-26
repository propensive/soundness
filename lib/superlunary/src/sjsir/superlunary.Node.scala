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

object Node:
  // What runs the staged code inside Node: its JavaScript engine, which is given a script, or
  // its WebAssembly engine, which is given a module and the script which loads it.
  enum Engine:
    case JavaScript, WebAssembly

  // Whether there is a `node` to run a script with, on the path of this process.
  def available: Boolean =
    try ProcessBuilder("node", "--version").redirectErrorStream(true).nn.start().nn.waitFor() == 0
    catch case _: java.io.IOException => false

  // The staging compiler names the class it makes, and puts it in the empty package, so what
  // calls it is there too. Nothing finds a class by its name in a linked script, so the
  // script's entry point is compiled with each quote: it reads the form the values cross in
  // from the file it is given, and writes the form the result crosses in to another, since
  // what the staged code prints is on standard output.
  //
  // It is compiled beside a stand-in for that class, since the compiler will not read a class
  // which has no TASTy, as the staging compiler's has none; the stand-in is deleted before the
  // script is linked, and the staged class is linked in its place.
  private val entry: Text =
    t"""|class `Generated$$Code$$From$$Quoted`:
        |  def apply(): Any = null
        |
        |object SuperlunaryMain:
        |  def main(arguments: scala.Array[String]): Unit =
        |    val fs = scala.scalajs.js.Dynamic.global.process.getBuiltinModule("fs")
        |    val files = scala.scalajs.js.Dynamic.global.process.argv
        |    val input = files.selectDynamic("2")
        |    val output = files.selectDynamic("3")
        |    val form = fs.readFileSync(input, "utf8").asInstanceOf[String]
        |    val staged = new `Generated$$Code$$From$$Quoted`()
        |    val function = staged.apply().asInstanceOf[String => String]
        |    fs.writeFileSync(output, function.apply(form))
        |""".s.stripMargin.tt

// A rig whose staged code runs under Node: the quote is compiled for Scala.js, against what the
// build says the dispatching module's dependencies are there, linked into a script, and run in
// a process of its own for each dispatch.
case class Node(engine: Node.Engine = Node.Engine.JavaScript)(using Classloader)
  ( using counterparts: Counterparts )
extends Rig:
  type Result[output] = output
  type Form = Text
  type Target = Path on Local
  type Transport = Json

  protected val scalac: Scalac[3.7, Toolchain.Universe.Classfile] =
    Scalac(List(scalacOptions.experimental))

  private def counterpart(using Tactic[Rig.Error]): List[Text] =
    val entries = counterparts.classpath(t"sjsir")

    if !entries.nil then entries else
      abort:
        Rig.Error
          ( Rig.Error.Reason.Staging,
            m"the build has not made this module's dependencies for Scala.js" )

  override def arguments(using Tactic[Rig.Error]): List[Text] =
    val classpath: Text = counterpart.join(java.io.File.pathSeparator.nn.tt)
    List(t"-scalajs", t"-classpath", classpath) + counterparts.options + scalac.commandLineArguments

  def stage(out: Path on Local)(using Tactic[Rig.Error]): Path on Local =
    // What the linker says is why a link failed, which the failure itself does not say.
    val reported: java.util.concurrent.ConcurrentLinkedQueue[Text] =
      java.util.concurrent.ConcurrentLinkedQueue()

    given linking: (Link.Event is Loggable) = new Loggable:
      type Self = Link.Event

      def log(level: Log.Level, timestamp: Long, event: => Link.Event): Unit =
        if level == Log.Level.Warn || level == Log.Level.Fail then event match
          case Link.Event.Message(message) => reported.add(message)
          case _                           => ()

    def said: Text =
      var lines: List[Text] = Nil
      reported.forEach { line => lines ::= line.nn }
      lines.reverse.join(t"; ")

    mitigate:
      case error: Link.Error =>
        // A linker which was stopped by an exception says nothing; the exception says why.
        val thrown: Message = error.reason match
          case Link.Error.Reason.Failed(trace) => m"${trace.className}: ${trace.message}"
          case _                               => m""

        Rig.Error(Rig.Error.Reason.Staging, m"${error.message}: $said $thrown")
          ( using error.diagnostics )

      case error: Async.Error    => Rig.Error(Rig.Error.Reason.Staging, error.message)(using error.diagnostics)
      case error: Compiler.Error => Rig.Error(Rig.Error.Reason.Staging, error.message)(using error.diagnostics)

    . protect:
        import probates.cancelProbate
        val staged: Path on Local = (out / "staged").on[Local]
        val beside: Path on Local = (out / "entry").on[Local]
        jnf.Files.createDirectories(jnf.Path.of(beside.encode.s))
        val entries: List[Classpath.Entry.Directory | Classpath.Entry.Jar] = counterpart.map(entry(_))
        val classpath: LocalClasspath = LocalClasspath(entries*)
        val linked: LocalClasspath = LocalClasspath((Classpath.Directory(beside) :: entries)*)

        supervise:
          val process =
            Scalac[3.7](Nil).targeting[Toolchain.Universe.Sjsir]
              (classpath)(Map(t"superlunary.scala" -> Node.entry), beside)

          if process.complete() != Compiler.Result.Success then
            val notices: Text = process.notices.map(_.message).join(t"; ")

            abort:
              Rig.Error
                ( Rig.Error.Reason.Staging,
                  m"the entry point of the staged code could not be compiled: $notices" )

          List("class", "sjsir", "tasty").foreach: extension =>
            jnf.Files.deleteIfExists:
              jnf.Path.of(beside.encode.s, s"Generated$$Code$$From$$Quoted.$extension")

          Toolchain(sjsEdges()).produce
            ( Deliverable.Emission(staged, linked),
              Toolchain.Universe.Sjsir,
              ( if engine == Node.Engine.WebAssembly then Wasm else Js(Js.Module.CommonJs) ),
              // A directory of its own: the linker deletes what it did not write there.
              (out / "linked").on[Local],
              Nil,
              List(EntryPoint(fqcn"SuperlunaryMain")) )

  private def entry(text: Text): Classpath.Entry.Directory | Classpath.Entry.Jar =
    if jnf.Files.isDirectory(jnf.Path.of(text.s)) then Classpath.Entry.Directory(text)
    else Classpath.Entry.Jar(text)

  protected def invoke[output](stage: Stage[output, Form, Target])(using Tactic[Rig.Error])
  :   output =
    stage.remote: input =>
      // A module is loaded by the script the linker writes beside it, which is an ES module:
      // Node reads it as one where the directory's `package.json` says so.
      val linked = jnf.Path.of(stage.target.encode.s).nn
      val wasm: Boolean = engine == Node.Engine.WebAssembly
      val script: String = Universal.toString(if wasm then linked.resolveSibling("main.js").nn else linked)

      if wasm then
        jnf.Files.writeString(linked.resolveSibling("package.json"), """{"type": "module"}""")

      val sent = jnf.Files.createTempFile("superlunary", ".in").nn
      val returned = jnf.Files.createTempFile("superlunary", ".out").nn

      try
        jnf.Files.writeString(sent, input.s)

        val builder =
          ( if wasm
            then
              ProcessBuilder
                ( "node", "--experimental-wasm-exnref", "--experimental-wasm-imported-strings", script,
                  Universal.toString(sent),
                  Universal.toString(returned) )
            else ProcessBuilder("node", script, Universal.toString(sent), Universal.toString(returned)) )
          . redirectOutput(ProcessBuilder.Redirect.INHERIT).nn
          . redirectErrorStream(false).nn

        val process =
          try builder.start().nn catch case error: java.io.IOException =>
            abort(Rig.Error(Rig.Error.Reason.Invocation, m"node could not be started"))

        val failure = String(process.getErrorStream.nn.readAllBytes().nn, "UTF-8").nn.tt
        val status: Int = process.waitFor()
        val code: Text = java.lang.Integer.toString(status).nn.tt

        if status == 0 then jnf.Files.readString(returned).nn.tt else
          abort:
            Rig.Error
              ( Rig.Error.Reason.Invocation,
                m"node exited with status $code: $failure" )

      finally
        jnf.Files.deleteIfExists(sent)
        jnf.Files.deleteIfExists(returned)
