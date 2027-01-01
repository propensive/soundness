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

import dotty.tools.dotc

import ambience.*
import anthology.*
import anticipation.*
import contingency.*
import distillate.*
import fulminate.*
import galilei.*
import gossamer.*
import hellenism.*
import prepositional.*
import serpentine.*
import vacuous.*

import environments.javaBaseEnvironment
import systems.javaBaseSystem
import workingDirectories.javaBaseWorkingDirectory

object ScalaNative:
  // Whether there is a C compiler to link an executable with, on the path of this process.
  def available: Boolean =
    try ProcessBuilder("clang", "--version").redirectErrorStream(true).nn.start().nn.waitFor() == 0
    catch case _: java.io.IOException => false

  // How the linker says that what it was given names a definition it was not given.
  private val unknown: String = "Unknown "

  // The class a line of the linker's names as one it was not given, if it names one: the line
  // says what kind of definition is unknown, and then its name, which for a member is the
  // class's, a dot and the member's.
  private def absent(line: String): Optional[String] =
    val start = Primitive.indexOf(line, unknown)

    if start < 0 then Unset else
      val words = Primitive.trim(Primitive.substring(line, start + unknown.length))
      val space = Primitive.indexOf(words, ' ')

      if space < 0 then Unset else
        val kind = Primitive.substring(words, 0, space)
        val rest = Primitive.trim(Primitive.substring(words, space + 1))
        val comma = Primitive.indexOf(rest, ',')
        val named = if comma < 0 then rest else Primitive.substring(rest, 0, comma)
        val signature = Primitive.indexOf(named, '(')
        val name = if signature < 0 then named else Primitive.substring(named, 0, signature)

        if kind == "type" then name else
          val member = Primitive.lastIndexOf(name, '.')
          if member < 0 then Unset else Primitive.substring(name, 0, member)

  // The program is given two files: it reads the form the values cross in from the first, and
  // writes the form the result crosses in to the second, since what the staged code prints is
  // on standard output.
  private val entry: Text =
    """|object SuperlunaryMain:
        |  def main(arguments: scala.Array[String]): Unit =
        |    val input = java.nio.file.Paths.get(arguments(0))
        |    val output = java.nio.file.Paths.get(arguments(1))
        |    val form = new String(java.nio.file.Files.readAllBytes(input), "UTF-8")
        |    val staged = new `Generated$Code$From$Quoted`()
        |    val function = staged.apply().asInstanceOf[String => String]
        |    java.nio.file.Files.write(output, function.apply(form).getBytes("UTF-8"))
        |""".stripMargin

  // A phase which does nothing, with the name of one a compiler reading TASTy does not have:
  // the plugin's own phases are placed by the phases they follow, and it names this one. It
  // goes when the compiler has a place for them itself (propensive/proscala#165).
  private class Typed extends dotc.core.Phases.Phase:
    def phaseName: String = "posttyper"
    def run(using dotc.core.Contexts.Context): Unit = ()

  private class Reader extends dotc.fromtasty.TASTYCompiler:
    override protected def frontendPhases: scala.List[scala.List[dotc.core.Phases.Phase]] =
      scala.List(scala.List(dotc.fromtasty.ReadTasty()), scala.List(Typed()))

  // The compiler which reads TASTy, with a place in its plan for the plugin's phases.
  private object recompiler extends dotc.Driver:
    override def newCompiler(using dotc.core.Contexts.Context): dotc.Compiler = Reader()

// A rig whose staged code is compiled for Scala Native and linked into an executable for this
// machine, which is run in a process of its own for each dispatch. `settings` say how it is
// linked: with which collector, and how far it is optimized.
case class ScalaNative(linking: List[Toolchain.Setting] = Nil)
  ( using Classloader )
  ( using counterparts: Counterparts )
extends LinkedRig:
  protected type Emitted = Toolchain.Universe.Nir
  protected def universe: Toolchain.Universe.Nir = Toolchain.Universe.Nir
  protected def platform: Text = "Scala Native"
  protected def entry: Text = ScalaNative.entry
  protected def absent(line: String): Optional[String] = ScalaNative.absent(line)
  protected override def recompiler: dotc.Driver = ScalaNative.recompiler
  protected override def settings: List[Toolchain.Setting] = linking

  // Scala Native is written by a plugin of the compiler's, which the build has, and names in
  // its manifest.
  protected def emitter(using Tactic[Rig.Error]): Toolchain.Universe.Emission[Emitted] =
    val jar: Text = counterparts.plugin("nir").or:
      abort:
        Rig.Error
          ( Rig.Error.Reason.Staging,
            m"the build has not said where the compiler's plugin for Scala Native is" )

    mitigate:
      case error: Path.Error => Rig.Error(Rig.Error.Reason.Staging, error.message)(using error.diagnostics)

    . protect(Toolchain.Universe.nir(using NirPlugin(jar.as[Path on Local])))

  private def host(using Tactic[Rig.Error]): Toolchain.Triple =
    Toolchain.Triple.host.or:
      abort(Rig.Error(Rig.Error.Reason.Staging, m"Scala Native has no runtime for this machine"))

  protected def linkage(using Tactic[Rig.Error]): (Artifact, List[Toolchain.Edge]) =
    val triple = host

    mitigate:
      case error: Toolchain.Error =>
        Rig.Error(Rig.Error.Reason.Staging, error.message)(using error.diagnostics)

    . protect((Artifact.Binary(triple), nativeEdges(triple)))

  // The linker names the executable itself, so it is whatever file it left there.
  protected def linked(directory: Path on Local): Path on Local = (directory / "main").on[Local]

  protected def invoke[output](stage: Stage[output, Form, Target])(using Tactic[Rig.Error])
  :   output =
    stage.remote: input =>
      exchange(input, "the executable"): (sent, returned) =>
        List(stage.target.encode, sent, returned)
