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

import java.nio.file.{Files, Paths}

import scala.jdk.CollectionConverters.IteratorHasAsScala

import soundness.*
import galilei.Local.pathOnLocal

import alphabets.hexLowerCase
import classloaders.threadContextClassloader
import logging.silentLogging
import probates.cancelProbate
import strategies.throwUnsafely
import systems.javaBaseSystem
import temporaryDirectories.systemTemporaryDirectory
import threads.platformThreads
import proscenium.dysasymptotics.linearSize

object Tests extends Suite("bytecode", m"Mandible tests"):

  def run(): Unit =
    test(m"Locate a known method on a classfile"):
      Classfile[StackTrace].let(_.methods.seek(_.name == t"rewrite")).present
    . assert(_ == true)

    test(m"Disassemble a known method's bytecode"):
      Classfile[StackTrace]
      . let(_.methods.seek(_.name == t"rewrite"))
      . let(_.bytecode)
      . lay(0)(_.instructions.size)
    . assert(_ > 0)

    test(m"Bytecode carries declared maxStack and maxLocals"):
      Classfile[StackTrace]
      . let(_.methods.seek(_.name == t"rewrite"))
      . let(_.bytecode)
      . lay((-1, -1))(bytecode => (bytecode.maxStack, bytecode.maxLocals))
    . assert((s, l) => s >= 0 && l >= 0)

    test(m"Bytes which are not a classfile raise Classfile.Error"):
      safely(Classfile(Data(1, 2, 3, 4))).absent
    . assert(identity)

    test(m"An abstract method has no bytecode"):
      Classfile[Runnable].let(_.methods.seek(_.name == t"run")).let(_.bytecode)
    . assert(_ == Unset)

    test(m"Dup on an empty stack leaves the stack unchanged"):
      Bytecode.Opcode.Dup.transform(Nil)
    . assert(_ == Nil)

    test(m"Method descriptor parser handles primitives and references"):
      Bytecode.Descriptor.parse(t"(Ljava/lang/String;I)V")
    . assert: parsed =>
        parsed.args.size == 2 && parsed.result.absent

    test(m"Method descriptor parser handles array types and return"):
      Bytecode.Descriptor.parse(t"([[Ljava/lang/Object;J)Z")
    . assert: parsed =>
        parsed.args.size == 2 && parsed.result == Bytecode.Frame.Z

    test(m"Detect virtual call as effectively static when receiver is a singleton"):
      // Construct: GETSTATIC Play$.MODULE$:LPlay$;  followed by  INVOKEVIRTUAL Play$.doIt()V
      val moduleFrame = Bytecode.Frame.L(t"Play$$")
      val getstatic =
        Bytecode.Instruction
          ( Bytecode.Opcode.Getstatic(t"Play$$", t"MODULE$$", t"LPlay$$;"),
            Unset,
            proscenium.List(moduleFrame),
            0 )

      val invoke =
        Bytecode.Instruction
          ( Bytecode.Opcode.Invokevirtual(t"Play$$", t"doIt", t"()V"),
            Unset,
            Nil,
            3 )

      Bytecode(Unset, List(getstatic, invoke), 1, 0).effectivelyStaticCalls
    . assert(_ == Set(3))

    test(m"A virtual call on an opaque receiver is not flagged as static"):
      val opaqueFrame = Bytecode.Frame.L(t"?")
      val getstatic =
        Bytecode.Instruction
          ( Bytecode.Opcode.Getstatic(t"Stage", t"thing", t"Ljava/lang/Object;"),
            Unset,
            proscenium.List(opaqueFrame),
            0 )

      val invoke =
        Bytecode.Instruction
          ( Bytecode.Opcode.Invokevirtual(t"Play$$", t"doIt", t"()V"),
            Unset,
            Nil,
            3 )

      Bytecode(Unset, List(getstatic, invoke), 1, 0).effectivelyStaticCalls
    . assert(_.nil)

    test(m"Linearizer inlines a resolvable static-dispatchable call"):
      val moduleFrame = Bytecode.Frame.L(t"Play$$")
      val getstatic =
        Bytecode.Instruction
          ( Bytecode.Opcode.Getstatic(t"Play$$", t"MODULE$$", t"LPlay$$;"),
            Unset,
            proscenium.List(moduleFrame),
            0 )

      val invoke =
        Bytecode.Instruction
          ( Bytecode.Opcode.Invokevirtual(t"Play$$", t"doIt", t"()V"),
            Unset,
            Nil,
            3 )

      val caller = Bytecode(Unset, List(getstatic, invoke), 1, 0)

      val calleeBody = proscenium.List
        ( Bytecode.Instruction(Bytecode.Opcode.Iconst1, Unset, proscenium.List(Bytecode.Frame.I), 0),
          Bytecode.Instruction(Bytecode.Opcode.Ireturn, Unset, Nil, 1) )
      val callee = Bytecode(Unset, calleeBody, 1, 0)

      val resolver: (Text, Text, Text) => Optional[Bytecode] =
        (o, n, d) => if o == t"Play$$" && n == t"doIt" then callee else Unset

      caller.linearize(resolver, maxDepth = 2).map(_.depth)
    . assert(_ == List(0, 0, 1, 1))

    test(m"Linearizer respects maxInstructions budget"):
      val noop =
        Bytecode.Instruction(Bytecode.Opcode.Nop, Unset, Nil, 0)
      val caller = Bytecode(Unset, List.fill(50)(noop), 0, 0)

      caller.linearize((_, _, _) => Unset, maxInstructions = 7).size
    . assert(_ == 7)
