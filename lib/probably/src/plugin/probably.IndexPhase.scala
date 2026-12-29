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
package probably

import scala.collection.mutable

import dotty.tools.dotc.*, ast.tpd, core.*, Contexts.*, Flags.*, plugins.*

class IndexPhase() extends PluginPhase:
  val phaseName: String                = "probablyIndex"
  override val runsAfter: Set[String]  = Set("typer")
  override val runsBefore: Set[String] = Set("pickler")

  override def runOn(units: List[CompilationUnit])(using Context): List[CompilationUnit] =
    val suite = Symbols.getClassIfDefined("probably.Suite")

    // If `probably.Suite` isn't on this compilation's classpath there is no suite, and no
    // test, for the plugin to record.
    if !suite.exists then units
    else
      val collectedSuites: mutable.Buffer[IndexWriter.Entry] = mutable.Buffer.empty
      val collectedTests: mutable.LinkedHashMap[String, (String, List[String])] =
        mutable.LinkedHashMap.empty

      val testable = Symbols.getClassIfDefined("probably.Testable")

      val sources: mutable.LinkedHashSet[String] = mutable.LinkedHashSet.empty

      units.foreach: unit =>
        sources += unit.source.path
        collect(unit, collectedSuites, suite)

        if testable.exists then
          val lines = TestsIndex.index(unit, testable, suite)

          // A source which declares nothing has no file, and so needs no digest.
          val digest = if lines.isEmpty then "" else SourceDigest(unit.source.textContent)
          collectedTests(unit.source.path) = (digest, lines)

      IndexWriter.mergeSuites(collectedSuites, sources.toSet)
      IndexWriter.writeTests(collectedTests)
      units

  private def collect
    ( unit:            CompilationUnit,
      collectedSuites: mutable.Buffer[IndexWriter.Entry],
      suite:           Symbols.Symbol )
    ( using Context )
  :   Unit =

    val sourceFile = unit.source.path

    val traverser = new tpd.TreeTraverser:
      def traverse(tree: tpd.Tree)(using Context): Unit =
        tree match
          case d: tpd.TypeDef if eligibleSuite(d.symbol) => recordSuite(d.symbol)
          case _                                         => ()

        traverseChildren(tree)

      private def eligibleSuite(symbol: Symbols.Symbol)(using Context): Boolean =
        symbol.isClass &&
          symbol.is(Module) &&
          isStablyAccessible(symbol) &&
          symbol.asClass.baseClasses.contains(suite)

      // A suite is stably accessible if every enclosing scope on the path from the root is a
      // package or a module (object). One nested inside a non-module class, a trait or a
      // method body cannot be named by a host, which has only its path to find it by.
      private def isStablyAccessible(symbol: Symbols.Symbol)(using Context): Boolean =
        var owner = symbol.owner
        var stable = true

        while stable && owner.exists && owner != Symbols.defn.RootClass do
          if owner.is(Method) then stable = false
          else if owner.isClass && !owner.is(Module) && !owner.is(Package) then stable = false
          else owner = owner.owner

        stable

      private def recordSuite(symbol: Symbols.Symbol)(using Context): Unit =
        collectedSuites += IndexWriter.Entry(sourcePath(symbol), sourceFile)

      private def stripDollar(name: String): String =
        if name.endsWith("$") then name.dropRight(1) else name

      private def sourcePath(symbol: Symbols.Symbol)(using Context): String =
        stripDollar(scala.Universal.toString(symbol.fullName).replace("$.", ".").nn)

    traverser.traverse(unit.tpdTree)
