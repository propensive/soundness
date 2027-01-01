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

import anthology.*
import anticipation.*
import contingency.*
import hellenism.*
import vacuous.*

object SjsirRig:
  // How the linker says that what it was given names a class it was not given: by the class,
  // by a method of it, or, of an object, by the module it is not.
  private val unlinked: String = "Referring to non-existent class "
  private val uncalled: String = "Referring to non-existent method "
  private val unloaded: String = "Cannot access module for non-module "

  // The class a line of the linker's names as one it was not given, if it names one.
  private def absent(line: String): Optional[String] =
    def after(prefix: String): Optional[String] =
      val start = Primitive.indexOf(line, prefix)

      if start < 0
      then Unset
      else Primitive.trim(Primitive.substring(line, start + Primitive.length(prefix)))

    after(unlinked).or(after(unloaded)).or:
      after(uncalled).let: method =>
        val signature = Primitive.indexOf(method, '(')
        val name = if signature < 0 then method else Primitive.substring(method, 0, signature)
        val member = Primitive.lastIndexOf(name, '.')
        if member < 0 then Unset else Primitive.substring(name, 0, member)

// A rig whose staged code is compiled for Scala.js, and linked as a script, a module or a
// component.
trait SjsirRig(using Classloader)(using counterparts: Counterparts) extends LinkedRig:
  protected type Emitted = Toolchain.Universe.Sjsir
  protected def universe: Toolchain.Universe.Sjsir = Toolchain.Universe.Sjsir
  protected def platform: Text = "Scala.js"

  protected def emitter(using Tactic[Rig.Error]): Toolchain.Universe.Emission[Emitted] =
    Toolchain.Universe.sjsir

  protected def absent(line: String): Optional[String] = SjsirRig.absent(line)
