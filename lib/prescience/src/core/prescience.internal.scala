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
package prescience

import scala.quoted.{Quotes, quotes}

import fulminate.*
import gigantism.*
import prepositional.*
import vacuous.*

object internal:

  // ── Tier A: static-path instance evaluation ───────────────────────────────
  // Obtains the live value behind a summoned instance `Expr` when — and only
  // when — its tree is a reference to a precompiled static object, or a
  // parameterless member of one. This mirrors what the compiler's own splice
  // interpreter does to run a macro implementation (`Interpreter.loadModule`
  // reads `MODULE$` through the macro classloader and invokes methods on it
  // reflectively), applied to a summoned given instead of the splice entry
  // point. The load and the cast are sound because the instance's class and
  // this macro's classes come from the same classloader.
  //
  // Anything else — a conditional given (an `Apply`), a lexically-scoped or
  // same-run instance (whose classfile does not exist yet) — yields `Unset`,
  // and the caller degrades to the next tier.
  private[prescience] def evaluate(term: Term)(using Quotes): Optional[AnyRef] =
    def loadModule(binaryName: String): Optional[AnyRef] =
      try
        val loaded = Class.forName(binaryName, true, macroClassloader).nn
        Optional(loaded.getField("MODULE$").nn.get(null))
      catch
        case _: ReflectiveOperationException => Unset
        case _: LinkageError                 => Unset

    def invokeMember(target: AnyRef, name: String): Optional[AnyRef] =
      try
        val method = runtimeClass(target).nn.getMethods.nn.find: method =>
          method.nn.getName == name && method.nn.getParameterCount == 0

        method match
          case Some(method) => Optional(method.nn.invoke(target))
          case None         => Unset
      catch
        case _: ReflectiveOperationException => Unset
        case _: LinkageError                 => Unset

    def moduleBinaryName(symbol: Symbol): String =
      val name = symbol.fullName
      if Primitive.endsWith(name, "$") then name else name+"$"

    def eval(term: Term): Optional[AnyRef] = term match
      case Term.Inlined(bindings, inner) if List.nil(bindings)   => eval(inner)
      case Term.Typed(inner, _)                                  => eval(inner)
      case Term.Block(statements, inner) if List.nil(statements) => eval(inner)

      case select @ Term.Select(qualifier, name) =>
        if select.symbol.lay(false)(definedInCurrentRun(_)) then Unset else select.symbol match
          case Symbol.Module(module) => loadModule(moduleBinaryName(module))
          case _                     => eval(qualifier).let(invokeMember(_, name))

      case ident: Term.Ident =>
        ident.symbol.let: symbol =>
          if definedInCurrentRun(symbol) then Unset else symbol match
            case Symbol.Module(module) =>
              loadModule(moduleBinaryName(module))

            case _ => symbol.owner match
              case Symbol.Module(owner) =>
                loadModule(moduleBinaryName(owner)).let(invokeMember(_, symbol.name))

              case _ =>
                Unset

      case _ =>
        Unset

    eval(term)

  private def macroClassloader: ClassLoader =
    // The Splicer installs the macro classloader as the thread context
    // classloader for the duration of the expansion.
    val contextual = Thread.currentThread.nn.getContextClassLoader
    if contextual != null then contextual else runtimeClass(this).getClassLoader.nn

  // The current compilation's output directory, through the compiler's own
  // context (reachable because `scala3-compiler` is on this module's
  // classpath). `None` when the output is virtual or the internals shift.
  private def currentOutputDirectory(using Quotes): Option[String] =
    try
      val ctx = Universal.cast[scala.quoted.runtime.impl.QuotesImpl](quotes).ctx
      given dotty.tools.dotc.core.Contexts.Context = ctx
      import dotty.tools.dotc.config.Settings.Setting.value

      Option(ctx.settings.outputDir.value.file).map(_.nn.getCanonicalPath.nn)
    catch case _: Exception => None

  // Whether a symbol's definition belongs to the compilation run in
  // progress: its classfile either does not exist yet or — worse — exists
  // stale from a previous incremental compile, so neither evaluation tier
  // may touch it and the caller must degrade to the runtime tier.
  private def definedInCurrentRun(symbol: Symbol)(using Quotes): Boolean =
    try
      val ctx = Universal.cast[scala.quoted.runtime.impl.QuotesImpl](quotes).ctx
      val run = ctx.run

      if run == null then false else
        val sources = run.nn.units.map(_.source.path).toSet
        symbol.position.lay(false): position => sources.contains(position.path)
    catch case _: Exception => false

  // The macro classpath minus the current output directory, so the staging
  // tier's inner compiler can never resolve a same-run definition against a
  // stale classfile.
  private def innerClasspath(using Quotes): String =
    val separator = java.io.File.pathSeparator.nn
    val full = dotty.tools.dotc.util.ClasspathFromClassloader(macroClassloader).nn

    currentOutputDirectory match
      case None =>
        full

      case Some(excluded) =>
        val entries = Primitive.split(full, separator)
        val joined = StringBuilder()
        var index = 0

        while index < entries.length do
          val entry = entries(index).nn

          val retain =
            try java.io.File(entry).getCanonicalPath != excluded
            catch case _: java.io.IOException => true

          if retain then
            if joined.nonEmpty then joined.append(separator)
            joined.append(entry)

          index += 1

        scala.Universal.toString(joined)

  // ── Tier B: implicit search under an in-macro staging compiler ────────────
  // Evaluates any instance that implicit search can resolve from *global*
  // scope (companions and package-level givens on the classpath): a fresh
  // `staging.Compiler` is constructed over the macro classloader — fresh, so
  // its nested-`run` guard cannot trip — and the search runs inside
  // `staging.run`, whose result is the live instance. The outer macro's
  // `Type` cannot cross into the inner context, so the field type travels by
  // `java.lang.Class`, rebuilt inside via `TypeRepr.typeConstructorOf` —
  // which restricts this tier to non-generic class types. Lexically-scoped
  // givens at the use site are invisible to the inner search, and each call
  // costs a full (in-memory) compiler run.
  // Loads, through `loader`, every class whose classfile is beneath `root`.
  private def preload(loader: ClassLoader, root: java.nio.file.Path): Unit =
    val walk = java.nio.file.Files.walk(root).nn

    try walk.forEach: file =>
      val relative = scala.Universal.toString(root.relativize(file).nn)

      if Primitive.endsWith(relative, ".class") then
        loader.loadClass
          ( Primitive.replace(relative.stdlib.dropRight(6), java.io.File.separatorChar, '.') )
    finally walk.close()

  // Deletes `root` and everything beneath it, depth-first; failing to is not an error.
  private def deleteTree(root: java.nio.file.Path): Unit =
    try
      val walk = java.nio.file.Files.walk(root).nn

      try walk.sorted(java.util.Comparator.reverseOrder()).nn.forEach: file =>
        java.nio.file.Files.deleteIfExists(file)
      finally walk.close()
    catch case _: java.io.IOException => ()

  private[prescience] def summonStaged[field: Lucid](using Quotes): Optional[Inlinable] =
    import scala.quoted.staging

    Type[field].classSymbol.let: classSymbol =>
      if definedInCurrentRun(classSymbol) then Unset else
        try
          val className = classSymbol.fullName
          Class.forName(className, false, macroClassloader).nn

          // The compiled snippet lands in a real directory, and the inner
          // compiler's classpath excludes the current output directory, so a
          // same-run instance can never resolve against a stale classfile from
          // a previous incremental compile. `-experimental` because the repo
          // compiles under experimental language features, so its symbols are
          // `@experimental`-tagged. The directory is deleted once the instance is
          // reconstructed (galilei's scratch directories are not available to prescience).
          val output: java.nio.file.Path = java.nio.file.Files.createTempDirectory("prescience").nn
          val outputDir: String = scala.Universal.toString(output)
          var keep: Boolean = false

          try
            given settings: staging.Compiler.Settings =
              staging.Compiler.Settings.make
                ( Some(outputDir),
                  scala.List("-experimental", "-classpath", innerClasspath) )

            given staging.Compiler = staging.Compiler.make(macroClassloader)
            val started = System.nanoTime

            val result: Any = staging.run:
              // The class is looked up again by name, under the inner compiler's `Quotes`.
              val fieldType =
                Symbol.Class.named(className).or(throw ClassNotFoundException(className)).tpe

              val target = Type.Refinement(Type[Inlinable], "Self", fieldType)

              // The summon is embedded in the snippet rather than performed here
              // eagerly: the run's expression builder executes post-typer (phase
              // `quotedFrontend`), where a failing implicit search asserts, while
              // an embedded `summonInline` resolves during the inner compiler's
              // own inlining phase — an ordinary search context.
              target.absolve match
                case '[target] => '{scala.compiletime.summonInline[target]}

            // The snippet's classes are now ordinary files in `outputDir`; a new
            // classloader over that directory (parented by the macro classloader,
            // which supplies the instance's own classes) can reconstruct the
            // instance independently of `staging.run`'s internal loader — the
            // basis for caching a compiled summon across expansions.
            val reloaded: Any =
              try
                val url = java.io.File(outputDir).toURI.nn.toURL.nn
                val loader = java.net.URLClassLoader(scala.Array(url), macroClassloader)
                val generated = loader.loadClass("Generated$Code$From$Quoted").nn
                val instance = generated.getConstructor().nn.newInstance()
                val value = generated.getMethod("apply").nn.invoke(instance)

                // Every class of the snippet is defined now, so that none is looked for in
                // the directory after it has been deleted.
                preload(loader, output)
                value
              catch
                // The instance from `staging.run`'s own loader may still read classes from
                // the directory, which is therefore left in place.
                case _: ReflectiveOperationException | _: LinkageError =>
                  keep = true
                  result

            val duration = (System.nanoTime - started)/1000000L

            // Gigantism and Fulminate have errors and warnings, but nothing which only informs.
            quotes.reflect.report.info
              ( s"staged summon for ${className} took ${duration}ms" )

            reloaded match
              case instance: Inlinable => instance
              case _                   => Unset
          finally if !keep then deleteTree(output)
        catch
          case _: ReflectiveOperationException => Unset
          case _: LinkageError                 => Unset
          case _: AssertionError               => Unset
          case _: Exception                    => Unset

  // ── The deriving macro ─────────────────────────────────────────────────────
  // One flat reader per case class: the input splits once, and each field's
  // code comes from its `Inlinable` instance — inlined when the instance is
  // evaluable at expansion time (tier A, then optionally tier B), a spliced
  // runtime call otherwise.
  def readStaged[value: Lucid](input: Term of String, staging: Term of Boolean): Macro[value] =
    val useStaging: Boolean = staging.value.or(halt(m"the staging flag must be a literal"))
    val tpe = Type[value].dealias
    val classSymbol = tpe.classSymbol.or(halt(m"reading requires a case class"))

    if !classSymbol.caseClass then halt(m"reading requires a case class")

    tpe match
      case Type.Applied(_, _*) => halt(m"generic case classes are out of scope for the PoC")
      case _                   => ()

    def readField(index: Int, field: Symbol.Field, parts: Term of scala.Array[String]): Term =
      val fieldType = tpe.memberType(field).dealias

      fieldType.absolve match
        case '[fieldType] =>
          val fieldTerm: Term of String = '{$parts(${Term(index)})}

          val instanceTerm = Term.summon[fieldType is Inlinable].or:
            halt(m"no Inlinable instance for field ${field.name}: ${fieldType.show}")

          def runtimeCall: Term = '{$instanceTerm.readRuntime($fieldTerm)}

          val instance: Optional[Inlinable] = evaluate(instanceTerm) match
            case instance: Inlinable => instance
            case _                   => if useStaging then summonStaged[fieldType] else Unset

          instance.lay(runtimeCall)(_.read(fieldTerm).narrow[fieldType])

    def readFields(index: Int, fields: List[Symbol.Field], parts: Term of scala.Array[String])
    :   List[Term] =

      fields match
        case field :: more => readField(index, field, parts) :: readFields(index + 1, more, parts)
        case _             => Nil

    def construct(parts: Term of scala.Array[String]): Term of value =
      Term.construct(tpe, readFields(0, classSymbol.fields, parts)*).narrow[value]

    ' {
        val parts: scala.Array[String] = Primitive.split($input, ",").map(_.nn)
        ${construct('parts)}
      }
