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

import ambience.*
import anthology.*
import anticipation.*
import aperture.*
import contingency.*
import eucalyptus.*
import galilei.*
import guillotine.*
import hellenism.*
import jacinta.*
import prepositional.*
import serpentine.*
import turbulence.*
import zephyrine.*

import systems.javaBaseSystem

// The rig's own classloader rather than the system classloader: they coincide in a plain
// `java -cp` process, but under a test-running host such as fume the rig (with the code it
// stages) lives in an isolating `URLClassLoader`, and the system loader knows only the host.
object Jvm extends Rig(using Classloader[Jvm.type]):
  type Result[output] = output
  type Form = Text
  type Target = LocalClasspath
  type Transport = Json

  def stage(out: Path on Local)(using Tactic[Rig.Error]): LocalClasspath = classpath(out)

  val scalac: Scalac[3.6, Toolchain.Universe.Classfile] =
    Scalac[3.6](List(scalacOptions.experimental))

  protected def invoke[output](stage: Stage[output, Form, Target])(using Tactic[Rig.Error])
  :   output =

    import workingDirectories.systemWorkingDirectory
    import environments.javaBaseEnvironment
    import logging.silentLogging

    import hieroglyph.codepages.utf8Codepage
    import temporaryDirectories.javaBaseTemporaryDirectory

    given backend: (FilesystemBackend on Local) = filesystemBackends.javaBaseFilesystem[Local]

    // The input goes in a scratch file, which `Executor` reads, and not on the command line,
    // whose length the operating system limits: a large input could not be launched at all.
    stage.remote: input =>
      mitigate:
        case error: Exec.Error =>
          Rig.Error(Rig.Error.Reason.Invocation, error.message)(using error.diagnostics)

        case error: Io.Error =>
          Rig.Error(Rig.Error.Reason.Invocation, error.message)(using error.diagnostics)

        case error: Truncation.Error =>
          Rig.Error(Rig.Error.Reason.Invocation, error.message)(using error.diagnostics)

      . protect:
          temporaryDirectory[Path on Local].open[Scratch.File](Read & Write): file ?=>
            file.write(Chain(input.in[Data]))
            val classpath = stage.target()
            val path = file.path
            sh"java -classpath $classpath superlunary.Executor ${Executor.InputFile} $path"
            . exec[Text]()
