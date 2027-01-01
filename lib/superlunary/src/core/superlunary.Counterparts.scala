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

import scala.quoted.*

import anticipation.*
import fulminate.*
import gossamer.*
import rudiments.*
import symbolism.*
import vacuous.*

// What a build says of the other universes a module's dependencies are built for. A quote
// staged where there is no JVM is compiled against what its dependencies are there, and
// nothing in a running program knows where that is: its build does, and says so in a manifest
// which it names to the compiler, as the module is compiled, in a macro setting.
//
// The manifest is a file of lines, each a key, a tab and a value: `classpath`, whose value is a
// universe, a tab and one entry of the classpath there (or the entry alone, which is then for
// Scala.js); `plugin`, whose value is a universe, a tab and the compiler plugin which writes
// for it, where the compiler does not itself; `option`, an option the module is compiled with;
// and `cache`, a directory where what is made may be kept between runs.
object Counterparts:
  // The manifest of the module this is expanded in: the one whose code dispatches a quote.
  inline given built: Counterparts = ${located}

  def located(using quotes: Quotes): Expr[Counterparts] =
    import quotes.reflect.*
    val told = CompilationInfo.XmacroSettings

    // `build.manifest` is the name a build gives it; `querencia.manifest` is what Soundness's
    // own build has called it.
    def setting(name: String): scala.Option[String] =
      told.find(Primitive.startsWith(_, name)).map(Primitive.substring(_, name.length))

    setting("build.manifest=").orElse(setting("querencia.manifest=")) match
        case scala.Some(path) => '{Counterparts(${Expr(path)})}

        case scala.None =>
          halt:
            m"""
              the build did not say what this module's dependencies are in another universe; a
              module which stages code for another platform must be compiled with
              -Xmacro-settings:build.manifest=…, naming a file which has the classpath its
              dependencies have there
            """

// The manifest is read when it is first asked about, and not as the program starts: a program
// which stages nothing for another universe needs nothing of it.
case class Counterparts(manifest: Text):
  private lazy val lines: List[(Text, Text)] =
    var found: List[(Text, Text)] = Nil

    try
      jnf.Files.readAllLines(jnf.Path.of(manifest)).nn.forEach: line0 =>
        val line: String = line0.nn
        val tab = Primitive.indexOf(line, '\t')

        if tab > 0
        then found ::= (Primitive.substring(line, 0, tab), Primitive.substring(line, tab + 1))
    catch case _: java.io.IOException => ()

    found.reverse

  // The classpath the module's dependencies have in `universe`, in the build's order; empty if
  // the build has not made them for it, or if the manifest is no longer where it was.
  def classpath(universe: Text): List[Text] =
    lines.bind: (key, value) =>
      if key != "classpath" then Nil else
        val tab = Primitive.indexOf(value, '\t')
        if tab < 0 then if universe == "sjsir" then List(value) else Nil
        else if Primitive.substring(value, 0, tab) == universe
        then List(Primitive.substring(value, tab + 1))
        else Nil

  // The compiler plugin which writes for `universe`, if the build names one.
  def plugin(universe: Text): Optional[Text] =
    val prefix: String = universe+"\t"

    val found = lines.find: (key, value) =>
      key == "plugin" && Primitive.startsWith(value, prefix)

    found.let: line =>
      Primitive.substring(line(1), prefix.length)

  // The options which decide how a definition expands, which a quote is compiled with again:
  // those of the compiler's own, the language's, and what the build tells the module's macros,
  // the manifest among it, since a macro is expanded again wherever its call is compiled again.
  def options: List[Text] =
    val settings: List[Text] = lines.bind: (key, value) =>
      val kept: Boolean =
        Primitive.startsWith(value, "-Z") || Primitive.startsWith(value, "-language:")
        || Primitive.startsWith(value, "-Xmacro-settings:")

      if key == "option" && kept then List(value) else Nil

    settings + List(t"-Xmacro-settings:build.manifest=$manifest")

  def cache: Optional[Text] =
    lines.find(_(0) == "cache").let(_(1))
