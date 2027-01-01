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
package vivisection

import anticipation.*
import digression.*
import gossamer.*
import hellenism.*
import hyperbole.*
import proscenium.*
import rudiments.*
import vacuous.*

// Names inline positions from the TASTy the compiler wrote beside the debuggee's classfiles:
// given the `ScalaClass`-stratum class name and an origin position, it answers the definition
// the programmer wrote there — owner and name, demangled as stack traces render them. The
// classloader over the launch classpath fetches `.tasty` resources only; it never defines
// debuggee classes in the debugger's JVM. Lookups are memoized per class, absences included; a
// classpath whose TASTy disagrees with the SMAP-recorded source path yields nothing, and every
// absence degrades to the caller's fallback name.
class Namer(classpath: LocalClasspath):
  private lazy val classloader: Classloader =
    classpath.classloader(Classloader.Delegation.Preferential)

  private val files: Registry.Shared[Text, Optional[Tasty.File]] = Registry.Shared()

  def define(cls: Text, path: Text, line: Int): Optional[Text] =
    load(cls).let: tasty =>
      if !tasty.compiledFrom(path) then Unset else
        tasty.covering(line).head.let: definition =>
          val owners: List[Text] = definition.owners.reverse.map(display(_))
          val owner: Text = owners.filter(_ != "").join(".")
          val name = display(definition.name)
          if owner == "" then name else t"$owner.$name"

  private def load(name: Text): Optional[Tasty.File] =
    if files(_.defines(name)) then files(_.fetch(name, Unset)) else
      val file = fetch(name)
      files(_(name) = file)
      file

  // The resource path keeps the binary name exactly as the SMAP records it — `$u002E` escapes
  // are part of the file name on the classpath — and a miss walks outwards through `$`-joined
  // enclosing classes, as nested and module classes pickle under their top-level class.
  private def fetch(name: String): Optional[Tasty.File] =
    val resource = Primitive.replace(name, '.', '/')+".tasty"
    val loaded: Optional[Tasty.File] = classloader(resource).lay(Unset)(Tasty.parse(_))

    loaded.or:
      Primitive.lastIndexOf(name, '$') match
        case -1 | 0 => Unset
        case index  => fetch(Primitive.substring(name, 0, index))

  // As `hyperbole.StackResolver.display`: drop a module class's trailing `$` and demangle
  // compiler-derived names, so resolved and raw frames read alike.
  private def display(name: Text): Text =
    StackTrace.rewrite(if Primitive.endsWith(name, "$") then name.stdlib.dropRight(1) else name)
