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
package larceny

import scala.collection.mutable as scm
import scala.language.adhocExtensions
import scala.util.chaining.*
import scala.util.control.NonFatal

import dotty.tools.*, dotc.*, util.*, reporting.*, core.*, config.Settings, Contexts.*

import proscenium.==

import Subcompiler.Diagnostic

// The compilation of a source within a compilation, whose diagnostics are what `demilitarize`
// gives a suite in place of its block.
object Subcompilation:
  class CustomReporter() extends Reporter, HideNonSensicalMessages:
    val errors: scm.ListBuffer[Diagnostic] = scm.ListBuffer()

    def doReport(diagnostic: reporting.Diagnostic)(using context: Context): Unit =
      val ordinal = diagnostic.msg.errorId.ordinal

      // An error is always recorded: if refining its position fails, it is reported at the
      // unrefined position, with no focus, rather than dropped, which would leave a check that
      // expects it seeing no error at all.
      val (focus, start, offset) =
        try located(diagnostic) catch case NonFatal(_) =>
          val position = diagnostic.pos

          if position.exists then ("", position.start, position.point - position.start)
          else ("", 0, 0)

      val message = diagnostic.msg.message
      errors += Diagnostic(ordinal, message, focus, start, offset, diagnostic.level)

    private def located(diagnostic: reporting.Diagnostic)(using context: Context)
    :   (String, Int, Int) =

      // Find the position to report. Inline / macro position chains have a
      // delicate structure:
      //   - the innermost link is in the macro's *definition* source; the
      //     outermost is the user's call site. We want a position in the
      //     user's source.
      //   - macros that synthesise a Position(sourceFile, start, end)
      //     (e.g. hypotenuse's bin/hex macros) emit numbers computed in
      //     their *own* source's coordinate space; dotty may relabel that
      //     position's source as the compilation unit's, which makes the
      //     numbers look user-source-shaped while pointing at unrelated
      //     content.
      //
      // Strategy: first walk to the outermost cuSource position — that's
      // the user's call-site span and therefore a trustworthy outer bound.
      // Then walk the chain again from the innermost end, preferring the
      // narrowest cuSource position that fits *inside* that bound. That
      // gives us the precise span when one exists (e.g. the splice in
      // x"<a>$bad</a>") while rejecting bogus inner positions whose
      // numbers don't fall inside the call site's span.
      val cuSource = context.compilationUnit.source

      var outermostInCu: SourcePosition | Null = null
      var cur = diagnostic.pos

      while cur.exists do
        if scala.Universal.equal(cur.source, cuSource) then outermostInCu = cur
        val outer = cur.outer

        cur =
          if scala.Universal.equal(outer, null) || scala.Universal.equal(outer, NoSourcePosition)
          then NoSourcePosition
          else outer

      var position = diagnostic.pos

      outermostInCu match
        case bound: SourcePosition =>
          var found: SourcePosition = bound
          var c = diagnostic.pos

          while c.exists do
            if
              scala.Universal.equal(c.source, cuSource) &&
                c.start >= bound.start &&
                c.end <= bound.end &&
                (c.end - c.start) < (found.end - found.start)
            then found = c

            val outer = c.outer

            c =
              if scala.Universal.equal(outer, null) ||
                scala.Universal.equal(outer, NoSourcePosition)
              then NoSourcePosition
              else outer

          position = found

        case null =>
          var outer = position.outer

          while
            !scala.Universal.equal(outer, null) && !scala.Universal.equal(outer, NoSourcePosition)
          do
            position = outer
            outer = position.outer

      val content = context.compilationUnit.source.textContent
      val focus = Primitive.substring(content, position.start, position.end)

      (focus, position.start, position.point - position.start)


  def compile
    ( language: List[Settings.Setting.ChoiceWithHelp[String]], classpath: String, source: String )
  :   List[Diagnostic] =

    compile(language, classpath, source, Set((0, Primitive.length(source))), Nil)


  def compile
    ( language:  List[Settings.Setting.ChoiceWithHelp[String]],
      classpath: String,
      source:    String,
      regions:   Set[(Int, Int)] )
  :   List[Diagnostic] =

    compile(language, classpath, source, regions, Nil)


  // `plugins` is a list of `-Xplugin:` paths (jar files or directories) that
  // should be loaded into the sub-compilation. The outer LarcenyTransformer
  // computes this from the parent compilation's `-Xplugin` settings minus
  // larceny itself, so the inner compile sees the same plugin pipeline that
  // production code would see — except for larceny, whose recursion would
  // re-fire on any `demilitarize(...)` calls in the sub-source. `ccNew`
  // propagates the parent's `-Ycc-new`, which selects the capture-checking
  // scheme but is not part of the `-language` settings. `zflags` carries the parent's
  // enabled `-Z<name>` behaviours, which are likewise outside `-language`.
  def compile
    ( language:  List[Settings.Setting.ChoiceWithHelp[String]],
      classpath: String,
      source:    String,
      regions:   Set[(Int, Int)],
      plugins:   List[String],
      ccNew:     Boolean = false,
      yimports:  List[String] = Nil,
      noPredef:  Boolean = false,
      warnings:  List[String] = Nil,
      zflags:    List[String] = Nil )
  :   List[Diagnostic] =

    object driver extends Driver:
      val currentContext: Context =
        val context = initCtx.fresh
        val context2 = context.setSetting(context.settings.classpath, classpath)
        val ccOptions = if ccNew then List("-Ycc-new") else Nil

        val importOptions =
          (if yimports.isEmpty then Nil else List(s"-Yimports:${yimports.mkString(",")}")) ++
            (if noPredef then List("-Yno-predef") else Nil)

        val pluginOptions = plugins.map: plugin => s"-Xplugin:$plugin"

        val args =
          scala.Array[String]("") ++ ccOptions ++ importOptions ++ zflags ++ warnings ++
            pluginOptions

        setup(args, context2).map(_(1)).get


      def run(source: String, regions: Set[(Int, Int)], errors: List[Diagnostic])
      :   List[Diagnostic] =

        if regions.isEmpty then errors else
          val reporter: CustomReporter = CustomReporter()
          val sourceFile: SourceFile = SourceFile.virtual("<subcompilation>", source)
          val context = currentContext.fresh

          // A FRESH `Compiler` per run (not merely per `compile` call). The
          // `recompile` loop below re-runs the sub-compilation once per blanked
          // error region; reusing one compiler across those runs lets the
          // `cc`/CheckCaptures phase carry a symbol from an earlier run into a
          // later one, crashing with `StaleSymbolException` under capture
          // checking. A new compiler each run gives independent phase instances.
          val scala3: Compiler = new Compiler()

          // A virtual output directory, private to this run: without one, `outputDir` is the
          // default `.`, the working directory shared by every compiler in the JVM, and plugins
          // which write indexes beside the classes (probably's) race there with any other
          // sub-compilation, since every one has the same source name (#2244).
          given context0: Context =
            context
            . setReporter(reporter)
            . setSetting(context.settings.outputDir, io.virtualDirectory("<subcompilation>"))
            . setSetting(context.settings.language, language)
            . setSetting(context.settings.classpath, classpath)
            . setSetting(context.settings.YstopBefore, List("genSJSIR"))
            . setSetting(context.settings.color, "never")

          scala3.newRun.tap: run =>
            run.compileSources(List(sourceFile))
            if !reporter.hasErrors then finish(scala3, run)

          val newErrors = reporter.errors.to(List)

          def recompile(todo: List[Diagnostic], done: Set[(Int, Int)], source: String)
          :   List[Diagnostic] =

            todo match
              case Nil =>
                if done.isEmpty then errors ::: newErrors
                else run(source, regions -- done, errors ::: newErrors)

              case error :: tail =>
                regions.find: (start, end) => error.point >= start && error.point <= end
                . match
                  case None =>
                    recompile(tail, done, source)

                  case Some(region@(from, to)) =>
                    if done.contains(region) then recompile(tail, done, source) else

                      val newSource =
                        Primitive.substring(source, 0, from)+"{}"+
                          Primitive.repeat(" ", to - from - 2)+Primitive.substring(source, to)

                      recompile(tail, done + region, newSource)

          // Only *errors* get their region blanked. Blanking exists so that an error in one
          // `demilitarize` block cannot stop the remaining blocks' diagnostics from being found:
          // the region is replaced with `{}` and the file recompiled. A warning does not stop
          // compilation, so blanking its region buys nothing and actively loses whatever else
          // that region would have reported on the next pass.
          recompile(newErrors.filter(_.error), Set(), source)


    driver.run(source, regions, Nil)
