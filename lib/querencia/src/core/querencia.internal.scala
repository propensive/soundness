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
package querencia

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file as jnf
import java.util as ju

import scala.collection.immutable.{List, Nil}
import scala.jdk.CollectionConverters.*
import scala.quoted.*
import scala.util.control.NonFatal

import dotty.tools.dotc.{ast, config, core, interfaces, quoted as compilerQuoted, Driver}

import anticipation.*
import fulminate.*

object internal:
  private val setting: String = "querencia.manifest="
  private val entryPoint: String = "QuerenciaScript"

  // A class-file string constant holds at most 65535 bytes of modified UTF-8, in which a
  // character takes up to three.
  private val chunkSize: Int = 21845

  // Splices a quote which `compile` pickled into the compilation which calls it: the Scala.js
  // compilation `compile` starts, of a source which is no more than a call to this.
  inline def unpickle(inline path: String): Unit = ${unpickleMacro('path)}

  def unpickleMacro(path: Expr[String])(using quotes: Quotes): Expr[Unit] =
    val strings: List[String] =
      jnf.Files.readAllLines(jnf.Path.of(path.valueOrAbort)).nn.asScala.toList

    Universal.cast[scala.quoted.runtime.QuoteUnpickler](quotes)
    . unpickleExprV2[Unit](strings, null, null)

  // What the build passes for a module which compiles quotes to JavaScript: the classpath its
  // dependencies have when compiled for Scala.js, the compiler options a quote's inline
  // expansions depend upon, and a directory where linked scripts are kept between compilations.
  private class Manifest(val path: String):
    val classpath: ju.ArrayList[String] = ju.ArrayList()
    val options: ju.ArrayList[String] = ju.ArrayList()
    private val caches: ju.ArrayList[String] = ju.ArrayList()
    def cache: String = if caches.isEmpty then "" else caches.get(0).nn

    jnf.Files.readAllLines(jnf.Path.of(path)).nn.forEach: line0 =>
      val line: String = line0.nn
      val tab = line.indexOf('\t')

      if tab > 0 then
        val value = line.substring(tab + 1).nn

        val key = line.substring(0, tab).nn

        if key == "classpath" then classpath.add(value)
        else if key == "option" then options.add(value)
        else if key == "cache" then caches.add(value)

  def compile(body: Expr[Quotes ?=> Expr[Unit]], module: Expr[Boolean])(using quotes: Quotes)
  :   Expr[Javascript] =

    import ast.tpd
    import core.Contexts.Context
    import core.Symbols.Symbol
    import config.Settings.Setting.value

    given context: Context = Universal.cast[scala.quoted.runtime.impl.QuotesImpl](quotes).ctx
    val isModule: Boolean = module.valueOrAbort

    val kind: Expr[Javascript.Kind] =
      if isModule then '{Javascript.Kind.Module} else '{Javascript.Kind.Script}

    def position(tree: tpd.Tree): gigantism.Position =
      Universal.cast[gigantism.Position](tree.sourcePos)

    // An editor expands the macro as its user types, and is given an empty script rather than
    // made to wait for a linker.
    if context.mode.is(core.Mode.Interactive) then '{Javascript($kind, "".tt)} else
      val quotes0: ju.ArrayList[tpd.Quote] = ju.ArrayList()

      val finder = new tpd.TreeTraverser:
        def traverse(tree: tpd.Tree)(using Context): Unit = tree match
          case quote: tpd.Quote => quotes0.add(quote)
          case _                => traverseChildren(tree)

      finder.traverse(Universal.cast[scala.quoted.runtime.impl.ExprImpl](body).tree)

      if quotes0.size != 1
      then halt(m"the code to compile to JavaScript must be written as a single quote, `'{…}`")

      val quote: tpd.Tree = quotes0.get(0).nn.body
      val defined: ju.HashSet[Symbol] = ju.HashSet()

      val definitions = new tpd.TreeTraverser:
        def traverse(tree: tpd.Tree)(using Context): Unit =
          tree match
            case tree: tpd.MemberDef => defined.add(tree.symbol)
            case tree: tpd.Bind      => defined.add(tree.symbol)
            case _                   => ()

          traverseChildren(tree)

      definitions.traverse(quote)

      // The quote is compiled again, elsewhere, so it may refer only to what is found there:
      // not to a value of the code around it, nor to a definition of the module it is in.
      val references = new tpd.TreeTraverser:
        def traverse(tree: tpd.Tree)(using Context): Unit =
          tree match
            case splice: tpd.Splice =>
              halt
                ( m"a value cannot yet be spliced into a quote which is compiled to JavaScript",
                  position(splice) )

            case tree: tpd.This
              if !tree.symbol.isStaticOwner && !defined.contains(tree.symbol) =>
              val name = tree.symbol.name.show.tt

              halt
                ( m"the quote refers to an instance of $name, which is outside the quote",
                  position(tree) )

            case tree: tpd.RefTree if tree.symbol.exists && !defined.contains(tree.symbol) =>
              val symbol = tree.symbol
              val name = symbol.name.show.tt

              tree match
                case _: tpd.Ident if !symbol.isStatic =>
                  halt(m"the quote refers to $name, which is outside the quote", position(tree))

                case _ =>
                  if !symbol.is(core.Flags.Package) && symbol.topLevelClass.isDefinedInCurrentRun
                  then halt
                    ( m"""
                        the quote refers to $name, which is defined in the module being compiled,
                        and is not on the JavaScript classpath; a quote may refer only to its own
                        definitions and to those of a dependency which is compiled for Scala.js
                      """,
                      position(tree) )

            case _ =>
              ()

          traverseChildren(tree)

      references.traverse(quote)

      val manifest: Manifest =
        val settings: List[String] = value(context.settings.XmacroSettings)

        settings.find(_.startsWith(setting)) match
          case Some(found) =>
            val path = found.substring(setting.length).nn

            if jnf.Files.isRegularFile(jnf.Path.of(path)) then Manifest(path) else halt:
              m"the JavaScript classpath manifest ${path.tt} does not exist"

          case _ =>
            halt:
              m"""
                the JavaScript classpath was not passed to the compiler; a module which compiles
                quotes to JavaScript must be compiled with -Xmacro-settings:querencia.manifest=…,
                which the `Scripted` trait of the Soundness build adds
              """

      val pickled: List[String] =
        try compilerQuoted.PickledQuotes.pickleQuote(tpd.Inlined(tpd.EmptyTree, Nil, quote))
        catch case NonFatal(error) =>
          halt(m"the quote could not be pickled: ${Universal.toString(error).tt}")

      if pickled.isEmpty then halt(m"the quote could not be pickled")

      // The pickled quote includes its positions, so a script is linked again when the code
      // above its quote changes. The manifest's name changes whenever its content does.
      val key: String =
        val digest = java.security.MessageDigest.getInstance("SHA-256").nn
        pickled.foreach: string => digest.update(string.getBytes(UTF_8))
        digest.update(manifest.path.getBytes(UTF_8))
        digest.update(config.Properties.versionString.getBytes(UTF_8))
        digest.update(if isModule then 1.toByte else 0.toByte)
        ju.HexFormat.of().nn.formatHex(digest.digest()).nn

      val cache: jnf.Path =
        if manifest.cache.isEmpty then jnf.Files.createTempDirectory("querencia").nn
        else jnf.Files.createDirectories(jnf.Path.of(manifest.cache)).nn

      val cached: jnf.Path = cache.resolve(key+".js").nn

      val source: String =
        if jnf.Files.isRegularFile(cached) then jnf.Files.readString(cached).nn else
          val work: jnf.Path = jnf.Files.createTempDirectory(cache, key.substring(0, 16)).nn

          try
            val classes: jnf.Path = jnf.Files.createDirectories(work.resolve("classes")).nn
            val tasty: jnf.Path = work.resolve("quote.tasty").nn
            val stub: jnf.Path = work.resolve(entryPoint+".scala").nn
            jnf.Files.write(tasty, pickled.asJava)

            val path = Universal.toString(tasty).replace("\\", "\\\\").nn.replace("\"", "\\\"").nn

            val signature = "def main(args: scala.Array[java.lang.String]): scala.Unit"
            val call = "querencia.internal.unpickle(\""+path+"\")"
            jnf.Files.writeString(stub, "object "+entryPoint+":\n  "+signature+" =\n    "+call+"\n")

            val classpath: String =
              java.lang.String.join(java.io.File.pathSeparator, manifest.classpath).nn

            val output: List[String] = List("-d", Universal.toString(classes))

            val arguments: List[String] =
              List
                ( List("-scalajs", "-color:never", "-classpath", classpath),
                  output,
                  manifest.options.asScala.toList,
                  List(Universal.toString(stub)) )

              . flatten

            val errors: ju.ArrayList[String] = ju.ArrayList()

            val reporter: interfaces.SimpleReporter = diagnostic =>
              if diagnostic.nn.level == interfaces.Diagnostic.ERROR
              then errors.add(diagnostic.nn.message)

            // [construction-fresh] the compiler is not capture-checked, so wants an array which
            // is pure; this one is fresh, and is not written to again
            val frozen: scala.Array[String]^{} =
              Universal.cast[scala.Array[String]^{}](Array(arguments*))

            Driver().process(frozen, reporter, null)

            if !errors.isEmpty then halt:
              m"""
                the quote could not be compiled for JavaScript:
                ${java.lang.String.join("\n", errors).nn.tt}
              """

            val linked: String | Null = Linker.link(classes, manifest.classpath, isModule, errors)

            if linked == null then halt:
              m"""
                the quote could not be linked as JavaScript:
                ${java.lang.String.join("\n", errors).nn.tt}
              """
            else
              val temporary: jnf.Path = work.resolve("script.js").nn
              jnf.Files.writeString(temporary, linked)
              jnf.Files.move(temporary, cached, jnf.StandardCopyOption.REPLACE_EXISTING)
              linked

          finally
            jnf.Files.walk(work).nn.sorted(ju.Comparator.reverseOrder()).nn.forEach: file =>
              jnf.Files.deleteIfExists(file)

      val builder: Expr[java.lang.StringBuilder] =
        scala.Range(0, source.length, chunkSize).foldLeft('{java.lang.StringBuilder()}):
          (builder, index) =>
            val chunk: Expr[String] =
              Expr(source.substring(index, scala.math.min(index + chunkSize, source.length)).nn)

            '{$builder.append($chunk).nn}

      '{Javascript($kind, $builder.substring(0).nn.tt)}

  // The Scala.js linker, which need only be on the classpath of a compilation which links.
  object Linker:
    import org.scalajs.linker as sjl
    import org.scalajs.linker.interface as sjli
    import org.scalajs.logging as sjlog

    import scala.concurrent.{Await, ExecutionContext}
    import scala.concurrent.duration.Duration

    // The linked script, or `null` with the linker's errors added to `errors`.
    def link
      ( classes: jnf.Path, classpath: ju.List[String], module: Boolean, errors: ju.List[String] )
    :   String | Null =

      given ExecutionContext = ExecutionContext.global

      object logger extends sjlog.Logger:
        def log(level: sjlog.Level, message: => String): Unit =
          if level == sjlog.Level.Error then errors.add(message)

        def trace(error: => Throwable): Unit = ()

      val kind = if module then sjli.ModuleKind.ESModule else sjli.ModuleKind.NoModule

      val configuration =
        sjli.StandardConfig().withModuleKind(kind).withOptimizer(true).withSourceMap(false)
        . withBatchMode(true)

      val entries: List[jnf.Path] = classes :: classpath.asScala.toList.map(jnf.Path.of(_).nn)

      val initializer =
        sjli.ModuleInitializer.mainMethodWithArgs(entryPoint, "main")

      try
        val containers = Await.result(sjl.PathIRContainer.fromClasspath(entries), Duration.Inf)._1
        val cache = sjl.StandardImpl.irFileCache().newCache
        val files = Await.result(cache.cached(containers), Duration.Inf)
        val output = sjl.MemOutputDirectory()
        val linker = sjl.StandardImpl.linker(configuration)
        Await.result(linker.link(files, List(initializer), output, logger), Duration.Inf)

        output.content("main.js") match
          case Some(bytes) =>
            String(bytes, UTF_8)

          case _ =>
            errors.add("the linker produced no script")
            null

      catch case NonFatal(error) =>
        if errors.isEmpty then errors.add(Universal.toString(error))
        null
