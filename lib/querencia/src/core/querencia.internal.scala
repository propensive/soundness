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

import dotty.tools.dotc.quoted as compilerQuoted
import dotty.tools.dotc.{ast, config, core, interfaces, reporting, util, Driver}

import anticipation.*
import distillate.*
import fulminate.*
import prepositional.*
import xenophile.*

object internal:
  // The compiler's symbols, names and sources, and the linker's levels, are told apart by which
  // object they are.
  private inline def same(left: AnyRef, right: AnyRef): Boolean = Universal.eq(left, right)

  // A build says what a module's macros may know of how it is built in a manifest, which it
  // names in a macro setting: `build.manifest`, or `querencia.manifest` as Soundness's own
  // build has called it.
  private val settings: List[String] = List("build.manifest=", "querencia.manifest=")
  private val target: String = "sjsir"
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

  // The name a script knows its spliced values by: an array, which the text put before the
  // script binds, and which nothing outside the script can see.
  private val values: String = "querenciaValues"

  // Stands in a quote for a value spliced into it: `compile` puts it in place of the splice,
  // and it expands in the Scala.js compilation into a read of that value from the script's
  // array. Scala.js is not on the classpath of the JVM compilation of this file, so its
  // dynamic selections are found by name where the macro runs.
  inline def spliced[value](inline index: Int): value = ${splicedMacro[value]('index)}

  def splicedMacro[value: Type](index: Expr[Int])(using quotes: Quotes): Expr[value] =
    import quotes.reflect.*

    def method(owner: Symbol): Symbol =
      val found = owner.methodMember("selectDynamic")
      if found.isEmpty then halt(m"Scala.js is not on the classpath") else found.head

    val global: Symbol = Symbol.requiredModule("scala.scalajs.js.Dynamic.global")
    val dynamic: Symbol = Symbol.requiredClass("scala.scalajs.js.Dynamic")
    def text(value: String): Term = Literal(StringConstant(value))
    val array: Term = Apply(Ref(global).select(method(global)), List(text(values)))
    val name: String = java.lang.Integer.toString(index.valueOrAbort).nn
    val element: Expr[Any] = Apply(array.select(method(dynamic)), List(text(name))).asExpr

    Expr.summon[value is Decodable in Js] match
      case Some(decodable) =>
        // The instance found has a type of its own, whose `Self` is not seen to be `value`.
        ' {
            val decoder: value is Decodable in Js = $decodable
            decoder.decoded(Js($element))
          }

      case _ =>
        halt(m"a spliced value has no way to be read from JavaScript")

  // A value as JSON. Only the carriers of `Encodable in Js` which are JSON values themselves
  // can be written.
  def literal(value: Js): String = scala.compiletime.asMatchable(value.value) match
    case value: String =>
      val builder: java.lang.StringBuilder = java.lang.StringBuilder("\"")

      Primitive.chars(value).forEach: char =>
        if char == '"' then builder.append("\\\"")
        else if char == '\\' then builder.append("\\\\")
        else if char < ' ' || char == '<' || char == 0x2028 || char == 0x2029
        then builder.append("\\u").nn.append(ju.HexFormat.of().nn.toHexDigits(char.toChar))
        else builder.append(char.toChar)

      builder.append("\"").nn.substring(0).nn

    case value: (Boolean | Byte | Short | Int | Double) =>
      Universal.toString(value)

    case value =>
      panic(m"a value which is not a string, number or boolean cannot be spliced")

  // The script with its spliced values: the linked code never changes, and reads the values
  // from an array which is parsed, as JSON, by the browser. A classic script is made the body
  // of a function, so that the array is not a global of the page.
  def assemble(module: Boolean, code: String, literals: List[String]): Text =
    if literals.isEmpty then code else
      // The JSON is the content of a JavaScript string, in which its own quotes and
      // backslashes are escaped again.
      val json: String = literals.mkString("[", ",", "]")
      val string: String = Primitive.replace(Primitive.replace(json, "\\", "\\\\"), "\"", "\\\"")
      val parse: String = "JSON.parse(\""+string+"\")"

      if module then "const "+values+" = "+parse+";\n"+code
      else "(("+values+") => {\n"+code+"\n})("+parse+");\n"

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
      val tab = Primitive.indexOf(line, '\t')

      if tab > 0 then
        val value = Primitive.substring(line, tab + 1)

        val key = Primitive.substring(line, 0, tab)

        // An entry of a classpath may say which universe it is for, before its path: a
        // manifest has the classpath of each universe its module is built with. And of the
        // options the module is compiled with, the ones which decide how a definition
        // expands are those a quote is compiled with again.
        if key == "classpath" then
          val split = Primitive.indexOf(value, '\t')
          if split < 0 then classpath.add(value)
          else if Primitive.substring(value, 0, split) == target
          then classpath.add(Primitive.substring(value, split + 1))
        else if key == "option" then
          if Primitive.startsWith(value, "-Z") || Primitive.startsWith(value, "-language:")
          then options.add(value)
        else if key == "cache" then caches.add(value)

    // The files the classpath has, by their paths within its entries.
    lazy val files: ju.Set[String] =
      val names: ju.HashSet[String] = ju.HashSet()

      def add(root: jnf.Path): Unit =
        val found = jnf.Files.walk(root).nn

        try
          val paths = found.map[String]: file =>
            Primitive.replace(Universal.toString(root.relativize(file.nn)), '\\', '/')

          names.addAll(paths.nn.toList)

        finally found.close()

      classpath.forEach: entry =>
        val root: jnf.Path = jnf.Path.of(entry.nn).nn

        if jnf.Files.isDirectory(root) then add(root)
        else if jnf.Files.isRegularFile(root) then
          val archive = jnf.FileSystems.newFileSystem(root).nn

          try add(archive.getPath("/").nn) finally archive.close()

      names

  // Reading a classpath takes long enough to be done once for each manifest; a manifest's name
  // changes whenever its content does.
  private val manifests: ju.concurrent.ConcurrentHashMap[String, Manifest] =
    ju.concurrent.ConcurrentHashMap()

  def compile
    ( body: Expr[Quotes ?=> Expr[Unit]], module: Expr[Boolean], scope: Expr[String] )
    ( using quotes: Quotes )
  :   Expr[Javascript] =

    import ast.tpd
    import ast.tpd.{appliedTo, appliedToNone, appliedToType, changeOwner, select}
    import core.Contexts.Context
    import core.Symbols.Symbol
    import config.Settings.Setting.value

    given context: Context = Universal.cast[scala.quoted.runtime.impl.QuotesImpl](quotes).ctx
    val isModule: Boolean = module.valueOrAbort

    // The kind of program the script is: the name of the global it runs with, which the
    // platform's definitions say what is found in.
    val global: String = scope.valueOrAbort

    val kind: Expr[Javascript.Kind] =
      if isModule then '{Javascript.Kind.Module} else '{Javascript.Kind.Script}

    def position(tree: tpd.Tree): gigantism.Position =
      Universal.cast[gigantism.Position](tree.sourcePos)

    // An editor expands the macro as its user types, and is given an empty script rather than
    // made to wait for a linker.
    if context.mode.is(core.Mode.Interactive) then '{Javascript($kind, "")} else
      val quotes0: ju.ArrayList[tpd.Quote] = ju.ArrayList()

      val finder = new tpd.TreeTraverser:
        def traverse(tree: tpd.Tree)(using Context): Unit = tree match
          case quote: tpd.Quote => quotes0.add(quote)
          case _                => traverseChildren(tree)

      finder.traverse(Universal.cast[scala.quoted.runtime.impl.ExprImpl](body).tree)

      if quotes0.size != 1
      then halt(m"the code to compile to JavaScript must be written as a single quote, `'{…}`")

      val written: tpd.Tree = quotes0.get(0).nn.body
      val extent: util.SourcePosition = quotes0.get(0).nn.sourcePos

      // The position in the source being compiled which a diagnostic of the second compiler
      // has, if it is within the quote; the stub which that compiler is given has no source
      // worth showing.
      def locate(diagnostic: interfaces.Diagnostic): util.SourcePosition | Null =
        val found = diagnostic.position.nn

        if !found.isPresent || !extent.exists then null else
          val position = found.get.nn
          // A pickled position names its source relative to the compiler's source root.
          val path = jnf.Path.of(position.source.nn.path.nn).nn.normalize.nn
          val here = jnf.Path.of(extent.source.path).nn.toAbsolutePath.nn.normalize.nn

          if !here.endsWith(path) || position.start < extent.start || position.end > extent.end
          then null
          else util.SourcePosition(extent.source, util.Spans.Span(position.start, position.end))

      val defined: ju.HashSet[Symbol] = ju.HashSet()

      val definitions = new tpd.TreeTraverser:
        def traverse(tree: tpd.Tree)(using Context): Unit =
          tree match
            case tree: tpd.MemberDef => defined.add(tree.symbol)
            case tree: tpd.Bind      => defined.add(tree.symbol)
            case _                   => ()

          traverseChildren(tree)

      definitions.traverse(written)

      // A symbol of the quote's own: one it defines, or, as a parameter of a type within it has
      // no definition to be found, one whose position is within it.
      def local(symbol: Symbol): Boolean =
        val within: Boolean = symbol.span.exists && extent.span.contains(symbol.span)
        defined.contains(symbol) || same(symbol.source, extent.source) && within

      // Whether an identifier, which has no prefix written, needs a value of the code around
      // the quote: a local value, or a member of a class which is not an object. An identifier
      // the compiler wrote for a member of an object has that object as its prefix.
      def enclosed(tree: tpd.Ident): Boolean = tree.tpe match
        case reference: core.Types.NamedType =>
          reference.prefix match
            case core.Types.NoPrefix         => true
            case prefix: core.Types.ThisType => !prefix.cls.isStaticOwner && !local(prefix.cls)
            case _                           => false

        case _ =>
          false

      // The quote is compiled again, elsewhere, so it may refer only to what is found there:
      // not to a value of the code around it, nor to a definition of the module it is in.
      val references = new tpd.TreeTraverser:
        def traverse(tree: tpd.Tree)(using Context): Unit =
          tree match
            // What a splice contains is code around the quote, and is checked as it is embedded.
            case splice: tpd.Splice =>
              ()

            case tree: tpd.This
              if !tree.symbol.isStaticOwner && !local(tree.symbol) =>
              val name = tree.symbol.name.show

              halt
                ( m"the quote refers to an instance of $name, which is outside the quote",
                  position(tree) )

            case tree: tpd.RefTree if tree.symbol.exists && !local(tree.symbol) =>
              val symbol = tree.symbol
              val name = symbol.name.show

              tree match
                case tree: tpd.Ident if !symbol.isStatic && enclosed(tree) =>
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

          tree match
            case _: tpd.Splice => ()
            case _             => traverseChildren(tree)

      references.traverse(written)

      // A splice is a value of the code around the quote, which that code encodes when the
      // script is made. In the quote, a read of that value from the script takes its place.
      val embed: Symbol =
        core.Symbols.requiredModule("querencia.Javascript").requiredMethod("embed")

      val conversion: Symbol =
        core.Symbols.requiredPackage("querencia.embeddings").requiredMethod("scriptEmbedding")

      // The conversion, or what `soundness.embeddings` exports it as, which is another method
      // with the same parameters.
      def converts(symbol: Symbol): Boolean =
        val exported: Boolean = symbol.is(core.Flags.Exported)
        same(symbol, conversion) || exported && same(symbol.name, conversion.name)

      val hole: Symbol = core.Symbols.requiredModule("querencia.internal").requiredMethod("spliced")
      val embedded: ju.ArrayList[Expr[String]] = ju.ArrayList()

      // The method a tree applies, and every argument it is applied to.
      def application(tree: tpd.Tree): (Symbol, List[tpd.Tree]) = tree match
        case tpd.Apply(function, arguments) =>
          val (symbol, earlier) = application(function)
          (symbol, earlier ++ arguments)

        case tpd.TypeApply(function, _)     => application(function)
        case tpd.Inlined(_, Nil, expansion) => application(expansion)
        case tpd.Typed(expression, _)       => application(expression)
        case tpd.Block(Nil, expression)     => application(expression)

        case tpd.Select(qualifier, name) if same(name, core.StdNames.nme.apply) =>
          application(qualifier)

        case _ =>
          (tree.symbol, Nil)

      val embedder = new tpd.TreeMap:
        override def transform(tree: tpd.Tree)(using Context): tpd.Tree = tree match
          case splice: tpd.Splice =>
            val (closure: Symbol, body: tpd.Tree) = splice.expr match
              case tpd.Block(definitions, _: tpd.Closure) if definitions.length == 1 =>
                definitions.head match
                  case definition: tpd.DefDef => (definition.symbol, definition.rhs)
                  case _                      => (core.Symbols.NoSymbol, splice.expr)

              case other =>
                (core.Symbols.NoSymbol, other)

            val (symbol, arguments) = application(body)

            val (value: tpd.Tree, encodable: tpd.Tree) =
              if same(symbol, embed) && arguments.length == 4 then (arguments(0), arguments(1))
              else if converts(symbol) && arguments.length == 4
              then (arguments(3), arguments(0))
              else halt
                ( m"""
                    only a value may be spliced into a quote which is compiled to JavaScript,
                    with `Javascript.embed` or by importing `embeddings.scriptEmbedding`
                  """,
                  position(splice) )

            def moved(tree: tpd.Tree): tpd.Tree =
              if closure.exists then tree.changeOwner(closure, context.owner) else tree

            val encoded: tpd.Tree =
              moved(encodable).select(core.Names.termName("encoded")).appliedTo(moved(value))

            val js: Expr[Js] = Universal.cast[quotes.reflect.Term](encoded).asExprOf[Js]
            val index: Int = embedded.size
            embedded.add('{querencia.internal.literal($js)})

            tpd.ref(hole).appliedToType(splice.tpe.widen)
            . appliedTo(tpd.Literal(core.Constants.Constant(index)))
            . withSpan(splice.span)

          case _ =>
            super.transform(tree)

      // In a script, a navigation is made where it is written. Elsewhere it is made when it is
      // called, since it may instead be written out as an attribute of a page; a script has no
      // other use for one. So a navigation which is a statement is made for its effect, and
      // one which a value is bound to is made once, and the value holds what it yielded.
      //
      // A value bound here has the type the compiler gave it before any navigation had a
      // foreign type, which is no more than `Foreign`. Each use of one is therefore given the
      // navigation it was bound to again, for its type alone: see `Foreign.recall`.
      val foreign: Symbol = core.Symbols.requiredClass("xenophile.Foreign")
      val companion: Symbol = core.Symbols.requiredModule("xenophile.Foreign")
      val perform: Symbol = companion.requiredMethod("perform")
      val hold: Symbol = companion.requiredMethod("hold")
      val recall: Symbol = companion.requiredMethod("recall")
      // The values bound in the quote, each with the navigation it is bound to: few, and
      // looked for as the objects they are.
      var shapes: List[(Symbol, tpd.Tree)] = Nil

      def shape(symbol: Symbol): Option[tpd.Tree] =
        shapes.find { (bound, _) => same(bound, symbol) }.map(_(1))

      val call: Symbol = core.Symbols.requiredPackage("xenophile").requiredMethod("call")

      // The terminal `call`, or what `soundness` exports it as.
      def called(symbol: Symbol): Boolean =
        same(symbol, call) || symbol.is(core.Flags.Exported) && same(symbol.name, call.name)

      // A `call` with no type written is one the compiler read as a `Nothing`: it takes the
      // type which is wanted of a method's result only as a bound, and settles on the least
      // type within it. The type which is wanted is known here where the call is the whole of
      // what a value is bound to or of an argument, and is written in.
      def untyped(tree: tpd.Tree): Boolean = tree match
        case tpd.Apply(tpd.TypeApply(method, List(argument)), Nil) =>
          called(method.symbol) && argument.tpe.stripAnnots.isExactlyNothing

        case _ =>
          false

      def retyped(tree: tpd.Tree, wanted: core.Types.Type): tpd.Tree = tree match
        case tpd.Apply(tpd.TypeApply(method, List(_)), Nil) if untyped(tree) =>
          method.appliedToType(wanted.widen).appliedToNone.withSpan(tree.span)

        case tpd.Block(statements, result) =>
          tpd.cpy.Block(tree)(statements, retyped(result, wanted))

        case tpd.Typed(expression, _) =>
          retyped(expression, wanted)

        case inlined @ tpd.Inlined(call, bindings, expansion) if bindings.isEmpty =>
          tpd.cpy.Inlined(inlined)(call, bindings, retyped(expansion, wanted))

        case tpd.If(condition, yes, no) =>
          tpd.cpy.If(tree)(condition, retyped(yes, wanted), retyped(no, wanted))

        case _ =>
          tree

      val typing = new tpd.TreeMap:
        override def transform(tree: tpd.Tree)(using Context): tpd.Tree = tree match
          case definition: tpd.ValDef if !definition.rhs.isEmpty =>
            val value: tpd.Tree = retyped(definition.rhs, definition.tpt.tpe)
            tpd.cpy.ValDef(definition)(rhs = transform(value))

          // A call which is a statement is made for its effect. So is one which a block ends
          // with, if nothing which the block is the value of has said what is wanted of it.
          case tpd.Block(statements, result) =>
            val unit: core.Types.Type = core.Symbols.defn.UnitType

            val made: List[tpd.Tree] = statements.map: statement =>
              if statement.isTerm then transform(retyped(statement, unit)) else transform(statement)

            tpd.cpy.Block(tree)(made, transform(retyped(result, unit)))

          case tpd.Apply(method, arguments) if !untyped(tree) =>
            val wanted: List[core.Types.Type] = method.tpe.widen match
              case method: core.Types.MethodType => method.paramInfos
              case _                             => Nil

            val values: List[tpd.Tree] =
              if wanted.length != arguments.length then arguments
              else arguments.zip(wanted).map: (argument, info) =>
                if info.isRepeatedParam then argument else retyped(argument, info)

            tpd.cpy.Apply(tree)(transform(method), values.map(transform(_)))

          case _ =>
            if untyped(tree) then
              halt
                ( m"""
                    the type this is read as is not known from where it is written, and must
                    be given, as in `call[Text]()`
                  """,
                  position(tree) )

            super.transform(tree)

      def navigates(tree: tpd.Tree): Boolean =
        tree.isTerm && tree.tpe.widen.derivesFrom(foreign)

      // Whether a type says which foreign type a foreign value is of.
      def refined(tpe: core.Types.Type): Boolean = tpe.widen.dealias match
        case _: core.Types.RefinedType => true
        case _                         => false

      def performed(tree: tpd.Tree): tpd.Tree = tree match
        case tpd.If(condition, yes, no) =>
          tpd.If(condition, performed(yes), performed(no)).withSpan(tree.span)

        case tpd.Block(statements, result) =>
          tpd.Block(statements, performed(result)).withSpan(tree.span)

        case _: tpd.Ident =>
          tree

        case _ =>
          if navigates(tree) then tpd.ref(perform).appliedTo(tree).withSpan(tree.span) else tree

      // Whether a definition binds a value to a navigation once: not a parameter, nor a
      // value which is made later, or again.
      def bindable(definition: tpd.ValDef): Boolean =
        val excluded = core.Flags.Lazy | core.Flags.Mutable | core.Flags.Param

        !definition.rhs.isEmpty && navigates(definition.rhs) && !definition.symbol.isOneOf(excluded)

      val eager = new tpd.TreeMap:
        override def transform(tree: tpd.Tree)(using Context): tpd.Tree = tree match
          case tpd.Block(statements, result) =>
            val made: List[tpd.Tree] = statements.map(transform(_)).map: statement =>
              if statement.isTerm then performed(statement) else statement

            tpd.cpy.Block(tree)(made, transform(result))

          case definition: tpd.ValDef if bindable(definition) =>
            // A `call` which is read as a foreign value says no more of it than `Foreign`,
            // and it is the navigation which was called that has the foreign type: that is
            // what is held.
            val navigation: tpd.Tree =
              val (symbol, arguments) = application(definition.rhs)

              if called(symbol) && arguments.nonEmpty then transform(arguments.head)
              else transform(definition.rhs)

            if !refined(definition.tpt.tpe) then shapes = (definition.symbol, navigation) :: shapes

            tpd.cpy.ValDef(definition)
              ( rhs = tpd.ref(hold).appliedTo(navigation).withSpan(definition.rhs.span) )

          case identifier: tpd.Ident if shape(identifier.symbol).isDefined =>
            // The navigation is written again at each use, with its own copies of whatever is
            // defined in it.
            val copy: tpd.Tree = new ast.TreeTypeMap().apply(shape(identifier.symbol).get)
            tpd.ref(recall).appliedTo(identifier).appliedTo(copy).withSpan(identifier.span)

          case _ =>
            super.transform(tree)

      val quote: tpd.Tree = eager.transform(typing.transform(embedder.transform(written)))

      val manifest: Manifest =
        val told: List[String] = value(context.settings.XmacroSettings)

        settings.flatMap: setting =>
          told.find(Primitive.startsWith(_, setting)).map: option =>
            Primitive.substring(option, Primitive.length(setting))
        . headOption match
          case Some(path) =>

            if !jnf.Files.isRegularFile(jnf.Path.of(path))
            then halt(m"the JavaScript classpath manifest ${path} does not exist")

            if manifests.size > 8 then manifests.clear()
            manifests.computeIfAbsent(path, key => Manifest(key.nn)).nn

          case _ =>
            halt:
              m"""
                the JavaScript classpath was not passed to the compiler; a module which compiles
                quotes to JavaScript must be compiled with -Xmacro-settings:build.manifest=…,
                naming a file which has the classpath its dependencies have for Scala.js
              """

      // A dependency which is not compiled for Scala.js is on the classpath here, but not on
      // the JavaScript classpath, where the second compiler would fail to find it.
      val available = new tpd.TreeTraverser:
        def traverse(tree: tpd.Tree)(using Context): Unit =
          tree match
            case tree: tpd.RefTree if tree.symbol.exists && !local(tree.symbol) =>
              val symbol = tree.symbol
              val owner = symbol.topLevelClass

              val scala: Boolean =
                owner.exists && !symbol.is(core.Flags.Package) && !owner.is(core.Flags.JavaDefined)

              if scala && owner.associatedFile != null then
                val file: String = Primitive.replace(owner.fullName.mangledString, '.', '/')

                val name: String =
                  if Primitive.endsWith(file, "$")
                  then Primitive.substring(file, 0, Primitive.length(file) - 1)
                  else file

                // A class which Scala 2 compiled has no TASTy.
                val found: Boolean =
                  List(".tasty", ".sjsir", ".class").exists: extension =>
                    manifest.files.contains(name+extension)

                if !found then
                  val shown = owner.showFullName

                  halt
                    ( m"""
                        the quote refers to $shown, which is not on the JavaScript classpath; a
                        quote may refer only to a dependency which is compiled for Scala.js
                      """,
                      position(tree) )

            case _ =>
              ()

          traverseChildren(tree)

      available.traverse(quote)

      val pickled: List[String] =
        try
          compilerQuoted.PickledQuotes.pickleQuote:
            tpd.Inlined(tpd.EmptyTree, Nil, quote).withSpan(quote.span)

        catch case NonFatal(error) =>
          halt(m"the quote could not be pickled: ${Universal.toString(error)}")

      // A quote is not pickled once the compilation has an error, which has been reported.
      if pickled.isEmpty then
        if context.reporter.hasErrors then throw scala.quoted.runtime.StopMacroExpansion()
        else halt(m"the quote could not be pickled")

      // The pickled quote includes its positions, so a script is linked again when the code
      // above its quote changes. The manifest's name changes whenever its content does.
      val key: String =
        val digest = java.security.MessageDigest.getInstance("SHA-256").nn
        pickled.foreach: string => digest.update(Primitive.getBytes(string, UTF_8.nn))
        digest.update(Primitive.getBytes(manifest.path, UTF_8.nn))
        digest.update(Primitive.getBytes(config.Properties.versionString, UTF_8.nn))
        digest.update(if isModule then 1.toByte else 0.toByte)
        digest.update(Primitive.getBytes(global, UTF_8.nn))
        ju.HexFormat.of().nn.formatHex(digest.digest()).nn

      // Without a directory from the build, linked scripts are kept in one which every
      // compilation shares, so nothing is left behind for each.
      val cache: jnf.Path =
        val shared: String =
          if Primitive.isEmpty(manifest.cache)
          then java.lang.System.getProperty("java.io.tmpdir").nn+java.io.File.separator+"querencia"
          else manifest.cache

        jnf.Files.createDirectories(jnf.Path.of(shared)).nn

      val cached: jnf.Path = cache.resolve(key+".js").nn

      val source: String =
        if jnf.Files.isRegularFile(cached) then jnf.Files.readString(cached).nn else
          // This is deleted when the script is linked, or fails to be: a macro has no scope
          // to be lent a scratch directory for.
          val work: jnf.Path =
            jnf.Files.createTempDirectory(cache, Primitive.substring(key, 0, 16)).nn

          try
            val classes: jnf.Path = jnf.Files.createDirectories(work.resolve("classes")).nn
            val tasty: jnf.Path = work.resolve("quote.tasty").nn
            val stub: jnf.Path = work.resolve(entryPoint+".scala").nn
            jnf.Files.write(tasty, pickled.asJava)

            val escaped = Primitive.replace(Universal.toString(tasty), "\\", "\\\\")
            val path = Primitive.replace(escaped, "\"", "\\\"")

            val signature = "def main(args: scala.Array[java.lang.String]): scala.Unit"
            val call = "querencia.internal.unpickle(\""+path+"\")"
            jnf.Files.writeString(stub, "object "+entryPoint+":\n  "+signature+" =\n    "+call+"\n")

            val classpath: String =
              java.lang.String.join(java.io.File.pathSeparator, manifest.classpath).nn

            val output: List[String] = List("-d", Universal.toString(classes))

            val arguments: List[String] =
              List
                ( List("-scalajs", "-color:never", "-classpath", classpath),
                  List("-Xmacro-settings:xenophile.scope="+global),
                  output,
                  manifest.options.asScala.toList,
                  List(Universal.toString(stub)) )

              . flatten

            val errors: ju.ArrayList[String] = ju.ArrayList()
            val diagnostics: ju.ArrayList[interfaces.Diagnostic] = ju.ArrayList()

            val reporter: interfaces.SimpleReporter = diagnostic =>
              if diagnostic.nn.level == interfaces.Diagnostic.ERROR
              then diagnostics.add(diagnostic.nn)

            // The compiler is not capture-checked, so wants an array which is pure: this one is
            // made here and frozen.
            val frozen: scala.Array[String]^{} =
              scala.caps.freeze(scala.Array[String](arguments*))

            Driver().process(frozen, reporter, null)

            // The quote was pickled with its positions, so an error the second compiler finds
            // in it is at a position in the source being compiled here, and is reported there.
            diagnostics.forEach: diagnostic =>
              val message: String = diagnostic.nn.message.nn

              locate(diagnostic.nn) match
                case position: util.SourcePosition =>
                  val text = "the quote could not be compiled for JavaScript: "+message
                  context.reporter.report(reporting.Diagnostic.Error(text, position))

                case _ =>
                  errors.add(message)

            if !errors.isEmpty then halt:
              m"""
                the quote could not be compiled for JavaScript:
                ${errors.iterator.nn.asScala.mkString("\n")}
              """

            if !diagnostics.isEmpty then throw scala.quoted.runtime.StopMacroExpansion()

            val linked: String | Null = Linker.link(classes, manifest.classpath, isModule, errors)

            if linked == null then halt:
              m"""
                the quote could not be linked as JavaScript:
                ${errors.iterator.nn.asScala.mkString("\n")}
              """
            else
              val temporary: jnf.Path = work.resolve("script.js").nn
              jnf.Files.writeString(temporary, linked)
              jnf.Files.move(temporary, cached, jnf.StandardCopyOption.REPLACE_EXISTING)
              linked

          finally
            jnf.Files.walk(work).nn.sorted(ju.Comparator.reverseOrder()).nn.forEach: file =>
              jnf.Files.deleteIfExists(file)

      val chunks: List[Expr[String]] =
        scala.Range(0, Primitive.length(source), chunkSize).toList.map: index =>
          val end = scala.math.min(index + chunkSize, Primitive.length(source))
          Expr(Primitive.substring(source, index, end))

      // The chunks are appended by one statement each: as one expression, a large script would
      // be nested more deeply than the compiler can type.
      ' {
          val builder: java.lang.StringBuilder =
            java.lang.StringBuilder(${Expr(Primitive.length(source))})

          $ {
              Expr.block
                ( chunks.map { chunk => '{builder.append($chunk); ()} },
                  ' {
                      Javascript
                        ( $kind,
                          querencia.internal.assemble
                            ( ${Expr(isModule)},
                              builder.substring(0).nn,
                              ${Expr.ofList(embedded.asScala.toList)} ) )
                    } )
            }
        }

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
          if same(level, sjlog.Level.Error) then errors.add(message)

        def trace(error: => Throwable): Unit = ()

      val kind = if module then sjli.ModuleKind.ESModule else sjli.ModuleKind.NoModule

      val configuration =
        sjli.StandardConfig().withModuleKind(kind).withOptimizer(true).withSourceMap(false)
        . withBatchMode(true)
        // `async` functions, which a script waits for a promise in, are of ECMAScript 2017.
        . withESFeatures(_.withESVersion(sjli.ESVersion.ES2017))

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
