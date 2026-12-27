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
import distillate.*
import eucalyptus.*
import fulminate.*
import galilei.*
import gossamer.*
import hellenism.*
import prepositional.*
import rudiments.*
import serpentine.*
import vacuous.*

import environments.javaBaseEnvironment
import logging.silentLogging
import pathInterfaces.pathOnLocal
import systems.javaBaseSystem
import workingDirectories.javaBaseWorkingDirectory

object Wasmtime:
  // Whether there is a `wasmtime` to run a component with, and the tools which make one, on
  // the path of this process.
  def available: Boolean =
    List("wasmtime", "wasm-tools", "wit-bindgen").all: tool =>
      try ProcessBuilder(tool, "--version").redirectErrorStream(true).nn.start().nn.waitFor() == 0
      catch case _: java.io.IOException => false

  // The WIT of the world a quote is linked against, as it is among this module's resources.
  private val wit: List[String] =
    List
      ( "world.wit",
        "deps/wasi-cli-0.2.0/package.wit",
        "deps/wasi-clocks-0.2.0/package.wit",
        "deps/wasi-filesystem-0.2.0/package.wit",
        "deps/wasi-http-0.2.0/package.wit",
        "deps/wasi-io-0.2.0/package.wit",
        "deps/wasi-random-0.2.0/package.wit",
        "deps/wasi-sockets-0.2.0/package.wit" )

  // What separates what the staged code printed from the form of its result, which follow one
  // another on the component's standard output.
  private val mark: String = "\u0000superlunary\u0000"

  // A component has no `main`, no arguments and no files it was not given, so the form the
  // values cross in is its standard input, and the form of the result is the last of its
  // standard output, after a mark which nothing prints. The interfaces it reads and writes
  // through are declared here and not taken from a library, so that a quote needs nothing of
  // its module's dependencies in order to run; they are as `wit-bindgen scala` writes them,
  // less what is not called.
  private val entry: Text =
    t"""|package superlunary.staged {
        |  import scala.scalajs.wit
        |  import scala.scalajs.wit.annotation._
        |
        |  @WitResourceImport("wasi:io/error@0.2.0", "error")
        |  trait Error {
        |    @WitResourceDrop
        |    def close(): Unit = wit.native
        |  }
        |
        |  @WitVariant
        |  sealed trait StreamError
        |
        |  object StreamError {
        |    final class LastOperationFailed(val value: Error) extends StreamError
        |
        |    object LastOperationFailed {
        |      def apply(value: Error): LastOperationFailed = new LastOperationFailed(value)
        |      def unapply(failed: LastOperationFailed): Some[Error] = Some(failed.value)
        |    }
        |
        |    object Closed extends StreamError
        |  }
        |
        |  @WitResourceImport("wasi:io/streams@0.2.0", "input-stream")
        |  trait InputStream {
        |    @WitResourceMethod("blocking-read")
        |    def blockingRead(length: wit.unsigned.ULong)
        |    :   wit.Result[Array[wit.unsigned.UByte], StreamError] = wit.native
        |
        |    @WitResourceDrop
        |    def close(): Unit = wit.native
        |  }
        |
        |  @WitResourceImport("wasi:io/streams@0.2.0", "output-stream")
        |  trait OutputStream {
        |    @WitResourceMethod("blocking-write-and-flush")
        |    def blockingWriteAndFlush(contents: Array[wit.unsigned.UByte])
        |    :   wit.Result[Unit, StreamError] = wit.native
        |
        |    @WitResourceDrop
        |    def close(): Unit = wit.native
        |  }
        |
        |  object Streams {
        |    @WitImport("wasi:cli/stdin@0.2.0", "get-stdin")
        |    def stdin(): InputStream = wit.native
        |
        |    @WitImport("wasi:cli/stdout@0.2.0", "get-stdout")
        |    def stdout(): OutputStream = wit.native
        |  }
        |
        |  @WitExportInterface
        |  trait Run {
        |    @WitExport("wasi:cli/run@0.2.0", "run")
        |    def run(): wit.Result[Unit, Unit]
        |  }
        |}
        |
        |@scala.scalajs.wit.annotation.WitImplementation
        |object SuperlunaryMain extends superlunary.staged.Run {
        |  import scala.scalajs.wit
        |  import superlunary.staged._
        |
        |  @scala.scalajs.wit.annotation.WitExport("wasi:cli/run@0.2.0", "run")
        |  def run(): wit.Result[Unit, Unit] = {
        |    val input = Streams.stdin()
        |    val read = new java.io.ByteArrayOutputStream()
        |    var open = true
        |
        |    while (open) input.blockingRead(4096L) match {
        |      case ok: wit.Ok[Array[Byte]] @unchecked => read.write(ok.value, 0, ok.value.length)
        |      case _                                  => open = false
        |    }
        |
        |    val form = new String(read.toByteArray(), "UTF-8")
        |    val staged = new `Generated$$Code$$From$$Quoted`()
        |    val function = staged.apply().asInstanceOf[String => String]
        |    val bytes = ("$mark"+function.apply(form)).getBytes("UTF-8")
        |    val output = Streams.stdout()
        |    var offset = 0
        |
        |    // No more than 4096 bytes are taken at once.
        |    while (offset < bytes.length) {
        |      val count = Math.min(4096, bytes.length - offset)
        |      output.blockingWriteAndFlush(java.util.Arrays.copyOfRange(bytes, offset, offset + count))
        |      offset += count
        |    }
        |
        |    new wit.Ok(())
        |  }
        |}
        |""".s.stripMargin.tt

// A rig whose staged code runs under wasmtime, as a component which exports `wasi:cli/run`, in
// a process of its own for each dispatch. It is linked against `world`, or, with none given,
// against one which imports every interface of WASI 0.2 that Soundness has a backend for.
case class Wasmtime(world: Optional[Wasi.World] = Unset)(using Classloader)
  ( using counterparts: Counterparts )
extends SjsirRig:
  protected def entry: Text = Wasmtime.entry

  // A component is not started: wasmtime calls the `run` it exports.
  override protected def entryPoints: List[EntryPoint] = Nil

  // The world's WIT is written out where the linker's tools can read it, once for the rig.
  private lazy val standard: Text =
    val directory = jnf.Files.createTempDirectory("superlunary").nn
    deleteOnShutdown(directory)

    Wasmtime.wit.each: name =>
      val file = directory.resolve(name).nn
      jnf.Files.createDirectories(file.getParent)
      val stream = classOf[Wasmtime].getResourceAsStream(s"/superlunary/wit/$name").nn
      try jnf.Files.copy(stream, file) finally stream.close()

    Universal.toString(directory).tt

  protected def linkage(using Tactic[Rig.Error]): (Artifact, List[Toolchain.Edge]) =
    given Wasi.World = world.or:
      mitigate:
        case error: Path.Error =>
          Rig.Error(Rig.Error.Reason.Staging, error.message)(using error.diagnostics)

      . protect(Wasi.World(standard.as[Path on Local], t"staged"))

    given WasiToolchain =
      mitigate:
        case error: Toolchain.Error =>
          Rig.Error(Rig.Error.Reason.Staging, error.message)(using error.diagnostics)

      . protect(WasiToolchain())

    (Wasi(Wasi.Version.Wasip2), List(sjsEdges.wasi()))

  protected def linked(directory: Path on Local): Path on Local = (directory / "main.wasm").on[Local]

  protected def invoke[output](stage: Stage[output, Form, Target])(using Tactic[Rig.Error])
  :   output =
    stage.remote: input =>
      // The proposals a component of Scala.js's uses, and every interface the world imports.
      val builder =
        ProcessBuilder
          ( "wasmtime", "run", "-W", "function-references,gc,exceptions", "-S", "http", "-S",
            "inherit-network", stage.target.encode.s )
        . redirectError(ProcessBuilder.Redirect.INHERIT).nn

      val process =
        try builder.start().nn catch case error: java.io.IOException =>
          abort(Rig.Error(Rig.Error.Reason.Invocation, m"wasmtime could not be started"))

      val sent = process.getOutputStream.nn
      try sent.write(input.s.getBytes("UTF-8")) finally sent.close()
      val written = String(process.getInputStream.nn.readAllBytes().nn, "UTF-8").nn
      val status: Int = process.waitFor()
      val code: Text = java.lang.Integer.toString(status).nn.tt
      val mark = written.lastIndexOf(Wasmtime.mark)

      // What the staged code printed is passed on, as it would be had it run here.
      val printed = if mark < 0 then written else written.substring(0, mark).nn
      if !printed.isEmpty then java.lang.System.out.nn.print(printed)

      if status != 0 then
        abort(Rig.Error(Rig.Error.Reason.Invocation, m"wasmtime exited with status $code"))
      else if mark < 0 then
        abort(Rig.Error(Rig.Error.Reason.Invocation, m"the component did not write its result"))
      else written.substring(mark + Wasmtime.mark.length).nn.tt
