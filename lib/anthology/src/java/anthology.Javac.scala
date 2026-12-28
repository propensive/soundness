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
package anthology

import java.net as jn
import java.util as ju
import javax.tools as jt

import ambience.*
import anticipation.*
import contingency.*
import denominative.*
import digression.*
import gossamer.*
import hellenism.*
import parasite.*
import prepositional.*
import vacuous.*

import murmuration.to
import rudiments.{map}

object Javac:
  private var Javac: jt.JavaCompiler = jt.ToolProvider.getSystemJavaCompiler().nn

  def refresh(): Unit = Javac = jt.ToolProvider.getSystemJavaCompiler().nn
  def compiler(): jt.JavaCompiler = Javac

  // The system compiler is the running JDK's, so its version is the runtime's: `25.0.4`.
  def version: Text = Universal.toString(Runtime.version().nn).tt

  // JavacOption → Javac.Option
  case class Option(flags: Text*)

case class Javac(options: List[Javac.Option]):
  def version: Text = Javac.version

  case class JavaSource(name: Text, code: Text)
  extends jt.SimpleJavaFileObject
    ( jn.URI.create(t"string:///$name".s), jt.JavaFileObject.Kind.SOURCE ):
    override def getCharContent(ignoreEncodingErrors: Boolean): CharSequence = code.s

  def apply(classpath: LocalClasspath)[path: Abstractable across Paths to Text]
    ( sources: Map[Text, Text], out: path )
    ( using System, Monitor, Probate )
  :   Compiler.Process logs Compiler.Event raises Compiler.Error =

    Log.info(Compiler.Event.Start)
    val process: Compiler.Process = Compiler.Process(version)

    val diagnostics = new jt.DiagnosticListener[jt.JavaFileObject]:
      def report(diagnostic: jt.Diagnostic[? <: jt.JavaFileObject] | Null): Unit =
        if diagnostic != null then
          val importance = diagnostic.getKind match
            case jt.Diagnostic.Kind.ERROR             => Compiler.Importance.Error
            case jt.Diagnostic.Kind.WARNING           => Compiler.Importance.Warning
            case jt.Diagnostic.Kind.MANDATORY_WARNING => Compiler.Importance.Warning
            case _                                    => Compiler.Importance.Info

          val span: Optional[Span] =
            if diagnostic.getPosition == jt.Diagnostic.NOPOS then Unset else
              Span.line
                ( diagnostic.getLineNumber.toInt.z,
                  diagnostic.getColumnNumber.toInt.z,
                  (diagnostic.getEndPosition - diagnostic.getPosition).toInt )

          process.put:
            Compiler.Notice
              ( importance,
                "name".tt,
                diagnostic.getMessage(ju.Locale.getDefault()).nn.tt,
                span )

    val options = List(t"-classpath", classpath(), t"-d", out.generic)
    val javaSources = sources.to[List].map(JavaSource(_, _)).to[java.util.List]
    Log.info(Compiler.Event.Running(List(t"javac", options.join(t" "))))

    async:
      try
        val success: Boolean =
          process.put(Compiler.Progress(0.1, t"javac"))

          Javac.compiler()
          . getTask(null, null, diagnostics, options.map(_.s).to[java.util.List], null, javaSources)
          . nn.call().nn.booleanValue()

        if success then process.put(Compiler.Progress(1.0, t"javac"))

        process.put(if success then Compiler.Result.Success else Compiler.Result.Failure)

      // Settled first, so that nothing which follows can leave `complete()` waiting.
      catch case error: Throwable =>
        process.crash(error)
        Javac.refresh()
        Log.fail(Compiler.Event.CompilerCrash)

    process
