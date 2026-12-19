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
package mandible

import scala.quoted.*

import ambience.*
import anthology.*
import anticipation.*
import contingency.*
import digression.*
import fulminate.*
import galilei.*
import gossamer.*
import hellenism.*
import inimitable.*
import iridescence.*
import nomenclature.*
import prepositional.*
import rudiments.seek
import serpentine.*
import turbulence.*
import vacuous.*
import errorDiagnostics.stackTracesDiagnostics
import pathInterfaces.pathOnLocal
import systems.javaBaseSystem


def disassemble(using codepoint: Codepoint)(code0: Quotes ?=> Expr[Any])(using TemporaryDirectory)
  ( using classloader: Classloader )
  ( using Tactic[Bytecode.Error] )
:   Bytecode =

  val uuid = Uuid()(using capricious.Random.secure)
  val out: Path on Local = temporaryDirectory/uuid

  val scalac: Scalac[3.6, Toolchain.Universe.Classfile] =
    Scalac[3.6](List(scalacOptions.experimental))

  // stdlib bridge: `staging.Compiler.Settings.make` is the Scala 3 staging API, and takes the
  // compiler's own `Option`/`List` of `String`.
  val settings: staging.Compiler.Settings =
    staging.Compiler.Settings.make(Some(out.encode.s), scalac.commandLineArguments.stdlib.map(_.s))

  given compiler: staging.Compiler = staging.Compiler.make(classloader.java)(using settings)

  mitigate:
    case Io.Error(_, _, _, _)     => Bytecode.Error(Bytecode.Error.Reason.ClassfileMissing)
    case Truncation.Error(_)      => Bytecode.Error(Bytecode.Error.Reason.ClassfileUnreadable)
    case Classfile.Error()        => Bytecode.Error(Bytecode.Error.Reason.ClassfileUnreadable)

  . protect:
      val file: Path on Local = out/"Generated$$Code$$From$$Quoted.class"
      val code: Quotes ?->{code0} Expr[Unit] = '{def _code(): Unit = $code0}
      staging.run(code)
      val classfile: Classfile = Classfile(file.read[Data])
      classfile.methods.seek(_.name == t"_code$$1").let(_.bytecode)
      . lay(abort(Bytecode.Error(Bytecode.Error.Reason.ClassfileUnreadable)))(_.embed(codepoint))


// The JDK's classfile labels, each one object, which have no companion of ours: the instance is
// given here, for this library alone.
private[mandible] given classfileLabelDiscernible
:   [ label <: java.lang.classfile.Label ] => (label is Discernible) =

  scala.Universal.cast[label is Discernible](proscenium.equalities.identityEquality[AnyRef])

type BytecodePalette = Palette:
  type Form = Srgb
  def bytecode: Color in Srgb
  def sourceCode: Color in Srgb
  def outline: Color in Srgb
