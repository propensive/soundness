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
import fulminate.*
import galilei.*
import gossamer.*
import hellenism.*
import prepositional.*
import rudiments.*
import serpentine.*
import symbolism.*
import vacuous.*

import pathInterfaces.pathOnLocal
import systems.javaBaseSystem

object Node:
  // What runs the staged code inside Node: its JavaScript engine, which is given a script, or
  // its WebAssembly engine, which is given a module and the script which loads it.
  enum Engine:
    case JavaScript, WebAssembly

  // Whether there is a `node` to run a script with, on the path of this process.
  def available: Boolean =
    try ProcessBuilder("node", "--version").redirectErrorStream(true).nn.start().nn.waitFor() == 0
    catch case _: java.io.IOException => false

  // The major release of the `node` on the path of this process, if there is one: the `24`
  // of `v24.1.0`.
  def release: Optional[Int] =
    try
      val process = ProcessBuilder("node", "--version").redirectErrorStream(true).nn.start().nn
      val said = String(process.getInputStream.nn.readAllBytes().nn, "UTF-8").nn.trim.nn
      val point = said.indexOf('.')

      if process.waitFor() != 0 || !said.startsWith("v") || point < 2 then Unset
      else Integer.parseInt(said.substring(1, point))

    catch
      case _: java.io.IOException   => Unset
      case _: NumberFormatException => Unset

  // Nothing finds a class by its name in a linked script, so the script's entry point is
  // compiled with each quote: it reads the form the values cross in from the file it is given,
  // and writes the form the result crosses in to another, since what the staged code prints is
  // on standard output.
  private val entry: Text =
    t"""|object SuperlunaryMain:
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

// A rig whose staged code runs under Node, in a process of its own for each dispatch. `flags`
// are given to `node` before the script: those of its engine, where a version of Node needs
// to be told how to run what it is given.
case class Node(engine: Node.Engine = Node.Engine.JavaScript, flags: List[Text] = Nil)
  ( using Classloader )
  ( using counterparts: Counterparts )
extends SjsirRig:
  protected def entry: Text = Node.entry

  protected def linkage(using Tactic[Rig.Error]): (Artifact, List[Toolchain.Edge]) =
    (if engine == Node.Engine.WebAssembly then Wasm else Js(Js.Module.CommonJs), sjsEdges())

  protected def linked(directory: Path on Local): Path on Local =
    if engine == Node.Engine.WebAssembly then (directory / "main.wasm").on[Local]
    else (directory / "main.js").on[Local]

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

        // The proposals a module of Scala.js's uses, which Node has behind flags.
        val proposals: List[Text] =
          if wasm then List(t"--experimental-wasm-exnref", t"--experimental-wasm-imported-strings")
          else Nil

        val command: java.util.ArrayList[String] = java.util.ArrayList()
        command.add("node")
        (proposals + flags).each { flag => command.add(flag.s) }
        command.add(script)
        command.add(Universal.toString(sent))
        command.add(Universal.toString(returned))

        val builder =
          ProcessBuilder(command)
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
