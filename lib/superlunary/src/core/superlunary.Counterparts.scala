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
import contingency.*
import fulminate.*
import denominative.*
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
      told.find(_.startsWith(name)).map(_.substring(name.length).nn)

    setting("build.manifest=").orElse(setting("querencia.manifest=")) match
        case scala.Some(path) => '{Counterparts(${Expr(path)}.tt)}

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
      jnf.Files.readAllLines(jnf.Path.of(manifest.s)).nn.forEach: line0 =>
        val line: String = line0.nn
        val tab = line.indexOf('\t')
        if tab > 0 then found ::= (line.substring(0, tab).nn.tt, line.substring(tab + 1).nn.tt)
    catch case _: java.io.IOException => ()

    found.reverse

  // The classpath the module's dependencies have in `universe`, in the build's order; empty if
  // the build has not made them for it, or if the manifest is no longer where it was.
  def classpath(universe: Text): List[Text] =
    lines.bind: (key, value) =>
      if key != t"classpath" then Nil else
        val tab = value.s.indexOf('\t')
        if tab < 0 then (if universe == t"sjsir" then List(value) else Nil)
        else if value.s.substring(0, tab).nn.tt == universe
        then List(value.s.substring(tab + 1).nn.tt)
        else Nil

  // The compiler plugin which writes for `universe`, if the build names one.
  def plugin(universe: Text): Optional[Text] =
    val prefix: String = universe.s+"\t"

    lines.find { (key, value) => key == t"plugin" && value.s.startsWith(prefix) }.let: line =>
      line(1).s.substring(prefix.length).nn.tt

  // The options which decide how a definition expands, which a quote is compiled with again:
  // those of the compiler's own, the language's, and what the build tells the module's macros,
  // the manifest among it, since a macro is expanded again wherever its call is compiled again.
  def options: List[Text] =
    val settings: List[Text] = lines.bind: (key, value) =>
      val kept: Boolean =
        value.s.startsWith("-Z") || value.s.startsWith("-language:")
        || value.s.startsWith("-Xmacro-settings:")

      if key == t"option" && kept then List(value) else Nil

    settings + List(t"-Xmacro-settings:build.manifest=$manifest")

  def cache: Optional[Text] =
    lines.find(_(0) == t"cache").let(_(1))
