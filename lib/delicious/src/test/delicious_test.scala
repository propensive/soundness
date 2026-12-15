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
package delicious

import java.nio.file.{Files, Paths}

import scala.collection.immutable as sci
import scala.jdk.CollectionConverters.IteratorHasAsScala

import soundness.*
import proscenium.dysasymptotics.linearSize // the suites read list sizes; the cost is irrelevant here
import stenography.Syntax.{Designator, Imports}

import galilei.Local.pathOnLocal
import logging.silentLogging
import probates.cancelProbate
import strategies.throwUnsafely
import systems.javaBaseSystem
import temporaryDirectories.systemTemporaryDirectory
import filesystemBackends.javaBaseFilesystem
import threads.platformThreads
import workingDirectories.javaBaseWorkingDirectory

object Tests extends Suite("diagnostics", m"Delicious Tests"):
  given palette: ScalaSyntaxPalette = new Palette:
    type Form = Srgb
    def background: Color in Srgb       = WebColors.Black
    def foreground: Color in Srgb       = WebColors.White
    def scalaError: Color in Srgb       = WebColors.Red
    def scalaNumber: Color in Srgb      = WebColors.Gold
    def scalaString: Color in Srgb      = WebColors.LimeGreen
    def scalaTerm: Color in Srgb        = WebColors.Silver
    def scalaType: Color in Srgb        = WebColors.Turquoise
    def scalaKeyword: Color in Srgb     = WebColors.Orange
    def scalaSymbol: Color in Srgb      = WebColors.Gray
    def scalaParenthesis: Color in Srgb = WebColors.Gray
    def scalaModifier: Color in Srgb    = WebColors.Orchid
    def scalaComment: Color in Srgb     = WebColors.DimGray
    def subdued: Color in Srgb          = WebColors.DimGray
    def accented: Color in Srgb         = WebColors.White
    def margin: Color in Srgb           = WebColors.DimGray

  val Esc: Char      = '\u001B'
  val Start: Char    = '\uE000'
  val End: Char      = '\uE001'
  val AttrsSep: Char = '\uE002'
  val TextSep: Char  = '\uE003'
  val AttrSep: Char  = '\u001F'

  def mark(kind: Text, attrs: List[(Text, Text)], text: Text): Text =
    val attributes = attrs.map { (key, value) => t"$key=$value" }.join(t"${AttrSep}")
    t"${Start}$kind${AttrsSep}$attributes${TextSep}$text${End}"

  def run(): Unit =
    test(m"Unmarked text parses as a single text node"):
      Markup.parse(t"type mismatch")
    . assert(_ == List(Markup.Textual(t"type mismatch")))

    test(m"A sym marker parses with its attributes"):
      Markup.parse(t"method ${mark(t"sym", List(t"name" -> t"act", t"full" -> t"example.act"), t"act")} here")
    . assert(_ == List
        ( Markup.Textual(t"method "),
          Markup.Symbolic(t"act", t"example.act", Rendition.Default, List(Markup.Textual(t"act"))),
          Markup.Textual(t" here") ))

    test(m"A name marker records whether it is a type name"):
      Markup.parse(mark(t"name", List(t"isType" -> t"true"), t"Elem"))
    . assert(_ == List(Markup.Named(true, Rendition.Default, List(Markup.Textual(t"Elem")))))

    test(m"An unknown marker kind falls back to a spanned node"):
      Markup.parse(mark(t"mystery", Nil, t"???"))
    . assert(_ == List(Markup.Spanned(t"mystery", Rendition.Default, List(Markup.Textual(t"???")))))

    test(m"A tree marker parses to its nodes, without the text that draws them"):
      val leaf = Markup.wrap(t"node", List(t"role" -> t"propose", t"name" -> t"puck"), t" ▸ propose puck")

      val root =
        Markup.wrap(t"node", List(t"role" -> t"resolving", t"name" -> t"Fairy"), t" ■ resolving Fairy\n └─$leaf")

      Markup.parse(Markup.wrap(t"tree", Nil, root)) match
        case List(tree: Markup.Tree) =>
          tree.nodes.map: node =>
            (node.role, node.name, node.nodes.map { child => (child.role, child.name) })

        case _ =>
          Nil
    . assert(_ == List((Markup.Role.Resolving, t"Fairy", List((Markup.Role.Propose, t"puck")))))

    test(m"A tree marker's plain text is the tree as it was drawn"):
      val leaf = Markup.wrap(t"node", List(t"role" -> t"found", t"name" -> t"Oberon"), t" ✓ found Oberon")
      Markup.plain(Markup.wrap(t"tree", List(t"omitted" -> t"3"), t" ■ resolving Fairy\n └─$leaf"))
    . assert(_ == t" ■ resolving Fairy\n └─ ✓ found Oberon")

    test(m"A node with a role nobody knows falls back to a spanned node"):
      Markup.parse(Markup.wrap(t"node", List(t"role" -> t"dreaming"), t"?")).map(_.plain)
    . assert(_ == List(t"?"))

    test(m"A written attribute's reserved characters survive the round trip"):
      Markup.parse(Markup.wrap(t"node", List(t"role" -> t"found", t"name" -> t"50% \uE000 A=B"), t"")) match
        case List(node: Markup.Node) => node.name
        case _                       => t""
    . assert(_ == t"50% \uE000 A=B")

    test(m"Renditions decode from their wire names"):
      Markup.parse(mark(t"sym", List(t"name" -> t"act", t"style" -> t"dcl"), t"def act: Int"))
    . assert(_ == List
        ( Markup.Symbolic(t"act", t"", Rendition.Declaration, List(Markup.Textual(t"def act: Int"))) ))

    test(m"Markers nest, and children keep their order"):
      val inner = mark(t"sym", List(t"name" -> t"act"), t"act")
      Markup.parse(mark(t"name", Nil, t"method $inner"))
    . assert(_ == List
        ( Markup.Named
            ( false,
              Rendition.Default,
              List
                ( Markup.Textual(t"method "),
                  Markup.Symbolic(t"act", t"", Rendition.Default, List(Markup.Textual(t"act"))) )) ))

    test(m"Percent-encoded attribute values decode"):
      Markup.parse(mark(t"sym", List(t"name" -> t"%003ainit%003a"), t"constructor"))
    . assert(_ == List
        ( Markup.Symbolic(t":init:", t"", Rendition.Default, List(Markup.Textual(t"constructor"))) ))

    test(m"A stray start marker is dropped"):
      Markup.parse(t"broken ${Start} text")
    . assert(_ == List(Markup.Textual(t"broken  text")))

    test(m"A stray end marker is dropped"):
      Markup.parse(t"broken ${End} text")
    . assert(_ == List(Markup.Textual(t"broken  text")))

    test(m"An unterminated marker splices its children into the parent"):
      Markup.parse(t"a ${Start}sym${AttrsSep}name=act${TextSep}nym")
    . assert(_ == List(Markup.Textual(t"a "), Markup.Textual(t"nym")))

    test(m"A truncated header is treated as text"):
      Markup.parse(t"a ${Start}sym no header end")
    . assert(_ == List(Markup.Textual(t"a sym no header end")))

    test(m"Plain text strips all markers"):
      val inner = mark(t"sym", List(t"name" -> t"act"), t"act")
      Markup.plain(t"method ${mark(t"name", Nil, t"call of $inner")} failed")
    . assert(_ == t"method call of act failed")

    test(m"A type marker carries its TASTy payload and placeholders"):
      val placeholder = t"0|local-type|Play|1||Play[Int]"
      Markup.parse(mark(t"type", List(t"tasty" -> t"QUJD", t"p" -> placeholder), t"Play[Int]"))
    . assert(_ == List
        ( Markup.Typed
            ( t"QUJD",
              List(Placeholder(0, Placeholder.Kind.LocalType, t"Play", 1, Unset, t"Play[Int]")),
              Rendition.Default,
              List(Markup.Textual(t"Play[Int]")) ) ))

    test(m"A placeholder decodes its six fields"):
      Placeholder.decode(t"3|skolem|x|0|Test.scala:5|x.type")
    . assert(_ == Placeholder(3, Placeholder.Kind.Skolem, t"x", 0, t"Test.scala:5", t"x.type"))

    test(m"A placeholder with an escaped pipe decodes"):
      Placeholder.decode(t"1|error|a%007cb|0||a|b")
    . assert(_ == Unset)

    test(m"An escaped pipe within a field decodes to a literal pipe"):
      Placeholder.decode(t"1|error|a%007cb|0||printed")
    . assert(_ == Placeholder(1, Placeholder.Kind.Error, t"a|b", 0, Unset, t"printed"))

    test(m"A non-numeric placeholder id is rejected"):
      Placeholder.decode(t"x|error|a|0||printed")
    . assert(_ == Unset)

    test(m"A placeholder with too few fields is rejected"):
      Placeholder.decode(t"1|error|a|0|")
    . assert(_ == Unset)

    test(m"An unknown placeholder kind is preserved"):
      Placeholder.decode(t"1|quantum|a|0||printed")
    . assert(_ == Placeholder(1, Placeholder.Kind.Other(t"quantum"), t"a", 0, Unset, t"printed"))

    test(m"A placeholder reference is recognized"):
      Placeholder.reference(t"⟨scala-diag:42⟩")
    . assert(_ == 42)

    test(m"A non-placeholder literal is not a reference"):
      Placeholder.reference(t"⟨scala-diag:esc:7⟩")
    . assert(_ == Unset)

    test(m"An escaped literal unescapes"):
      Placeholder.escaped(t"⟨scala-diag:esc:real text⟩")
    . assert(_ == t"real text")

    test(m"A semantic message finds nested type markers"):
      val typed = mark(t"type", List(t"tasty" -> t"QUJD"), t"List[Int]")
      SemanticMessage.parse(t"Found: ${mark(t"name", Nil, t"value of $typed")}").types.size
    . assert(_ == 1)

    test(m"A message without markers is not marked"):
      SemanticMessage.marked(t"ordinary message")
    . assert(_ == false)

    test(m"A message with markers is marked"):
      SemanticMessage.marked(mark(t"sym", Nil, t"act"))
    . assert(_ == true)

    test(m"Substitution replaces a placeholder sentinel"):
      val placeholder =
        Placeholder(0, Placeholder.Kind.LocalType, t"Local", 0, Unset, t"Bad.Local")

      val list = Syntax.Simple(Designator(t"scala.collection.immutable.List"))
      val syntax =
        Syntax.Application(list, List(Syntax.Primitive(t"\"⟨scala-diag:0⟩\"")), false)

      Reifier.substitute(syntax, List(placeholder))
    . assert(_ == Syntax.Application
        ( Syntax.Simple(Designator(t"scala.collection.immutable.List")),
          List(Syntax.Symbolic(t"Bad.Local")),
          false ))

    test(m"Substitution unescapes an escaped genuine literal"):
      Reifier.substitute(Syntax.Primitive(t"\"⟨scala-diag:esc:x⟩\""), Nil)
    . assert(_ == Syntax.Primitive(t"\"x\""))

    test(m"Substitution leaves other primitives alone"):
      Reifier.substitute(Syntax.Primitive(t"42"), Nil)
    . assert(_ == Syntax.Primitive(t"42"))

    // Payloads captured from a semdiag compiler run over:
    //   object Bad:
    //     class Local
    //     val xs: List[String] = List(1.5)
    //     def f: Option[Int] = List(new Local)
    // TASTy is version-locked (28.9-0, the stable 3.9.0 release), so these decode under any
    // compiler built from the 3.9.0-final-based stream.
    val stringPayload: Text =
      t"XKGrH5yJgJpTY2FsYSAzLjkuMC1SQzYtcHJvcGVuc2l2ZQAadmNlJOIHAAAAAAAAAACeAYRBU1RzAYZTdHJpbmcBhGphdmEBhGxhbmcCgoKDgIR1gUCE"

    val placeholderPayload: Text =
      t"XKGrH5yJgJpTY2FsYSAzLjkuMC1SQzYtcHJvcGVuc2l2ZQDQKNr7HmsuAAAAAAAAAADGAYRBU1RzAYRMaXN0AYVzY2FsYQGKY29sbGVjdGlvbgKCgoMBiWltbXV0YWJsZQKChIUBkuKfqHNjYWxhLWRpYWc6MOKfqYCIoYZ1gUCGSoc="

    proscalaLibrary().let: lib =>
      val jars = List("scala-library.jar", "scala3-library.jar").map(lib.resolve(_).nn)
      val classpath =
        LocalClasspath(jars.map { jar => Classpath.Entry.Jar(Universal.toString(jar).tt) }*)
      lazy val reifier = Reifier(classpath)
      given Imports = Imports.empty

      test(m"A pickled type payload reifies to a stenography rendering"):
        reifier.syntax(Markup.Typed(stringPayload, Nil, Rendition.Default, Nil)).let(_.text)
      . assert(_ == t"java.lang.String")

      test(m"A placeholder payload reifies with its placeholder substituted"):
        val placeholder =
          Placeholder(0, Placeholder.Kind.LocalType, t"Local", 0, t"Bad.scala:2", t"Bad.Local")

        reifier.syntax(Markup.Typed(placeholderPayload, List(placeholder), Rendition.Default, Nil))
        . let(_.text)
      . assert(_ == t"scala.collection.immutable.List[Bad.Local]")

      test(m"An unpicklable payload degrades to Unset"):
        reifier.syntax(Markup.Typed(t"bm90IHRhc3R5", Nil, Rendition.Default, Nil))
      . assert(_ == Unset)

      test(m"A marked message renders types through stenography"):
        val typed = mark(t"type", List(t"tasty" -> stringPayload), t"printed")
        SemanticMessage.parse(t"Required: $typed").render(reifier)
      . assert(_ == t"Required: java.lang.String")

      test(m"A styled rendering preserves the visible text"):
        val code = mark(t"code", Nil, t"List(1.5)")
        val typed = mark(t"type", List(t"tasty" -> stringPayload), t"printed")
        delicious.teletype(SemanticMessage.parse(t"Tree: $code has type $typed"))(reifier).plain
      . assert(_ == t"Tree: List(1.5) has type java.lang.String")

      test(m"A code sample is syntax-highlighted, not plain"):
        val code = mark(t"code", Nil, t"val x = 42")
        delicious.teletype(SemanticMessage.parse(t"code: $code"))(reifier)
      . assert(_ != e"code: val x = 42")

      test(m"Compiler styling is stripped before highlighting"):
        val code = mark(t"code", Nil, t"${Esc}[33m1.5d${Esc}[0m")
        delicious.teletype(SemanticMessage.parse(t"Tree: $code"))(reifier).plain
      . assert(_ == t"Tree: 1.5d")

      // End-to-end through the embedded compiler. Feature-detecting: a compiler
      // without semdiag (releases up to p5) produces no markup, and only the
      // fallback invariants are asserted.
      supervise:
        temporaryDirectory[soundness.Path on Local].open[Scratch](Read & Write): handle ?=>
          val out: soundness.Path on Local = handle.stem

          val source: Text =
            t"""|object Bad:
                |  class Local
                |  val xs: List[String] = List(new Local)
                |""".s.stripMargin.tt

          val process =
            Scalac[3.9](List(scalacOptions.semanticDiagnostics))
              (classpath)(Map(t"bad.scala" -> source), out)

          process.complete()
          val notices = process.notices.to[List]

          test(m"A failed compilation produces at least one error notice"):
            notices.count(_.importance == Compiler.Importance.Error)
          . assert(_ > 0)

          val marked = notices.filter(_.markup.present)

          if marked.nil then
            test(m"Without semdiag support, messages are plain and unmarked"):
              notices.all { notice => !SemanticMessage.marked(notice.message) }
            . assert(_ == true)
          else
            test(m"Semantic notices strip markers from the plain message"):
              marked.all { notice => !SemanticMessage.marked(notice.message) }
            . assert(_ == true)

            test(m"A semantic notice renders its types through stenography"):
              marked.map { notice => notice.markup.let(SemanticMessage.parse(_)).let(_.render(reifier)).or(t"") }
              . join(t"\n")
            . assert { rendered =>
                // `java.lang.String` (not the compiler-printed `String`) proves the type
                // came through stenography; `Bad.Local` proves placeholder substitution.
                rendered.subsumes(t"java.lang.String") && rendered.subsumes(t"Bad.Local")
              }

      // A macro's message is text the compiler passes on as it was written, markers and
      // all: Frontier's explanation of a contextual value nobody provides is a tree when the
      // notice arrives, and the same tree drawn in text for whoever reads the message.
      supervise:
        temporaryDirectory[soundness.Path on Local].open[Scratch](Read & Write): handle ?=>
          val out: soundness.Path on Local = handle.stem

          val source: Text =
            // The explanation is of the innermost value that is missing: the `Fairy`.
            t"""|package wood
                |import frontier.context.explainMissingContext
                |trait Fairy
                |class Bower(using val fairy: Fairy)
                |object Wood:
                |  given bower: (fairy: Fairy) => Bower = Bower()
                |  val titania: Bower = summon[Bower]
                |""".s.stripMargin.tt

          val options: List[Scalac.Option[3.9]] =
            List
              ( scalacOptions.semanticDiagnostics,
                Scalac.Option[3.9](t"-Zdiagnostic-givens"),
                Scalac.Option[3.9](t"-experimental") )

          val process = Scalac[3.9](options)(ownClasspath)(Map(t"wood.scala" -> source), out)
          process.complete()
          val notices = process.notices.to[List].filter(_.importance == Compiler.Importance.Error)

          def outline(node: Markup.Node): Text =
            val inner = if node.nodes.nil then t"" else node.nodes.map(outline).join(t"[", t" ", t"]")
            t"${node.role.word}:${node.name}$inner"

          test(m"A missing contextual value's explanation arrives as a tree"):
            notices.bind: notice =>
              notice.markup.let(SemanticMessage.parse(_)).lay(Nil)(_.trees).bind(_.nodes).map(outline)
          . assert(_ == List(t"resolving:wood.Fairy"))

          test(m"The same explanation's plain message draws the tree in text"):
            notices.map(_.message).join(t"\n")
          . assert: message =>
              message.subsumes(t"\n\n ■ resolving wood.Fairy\n") && !SemanticMessage.marked(message)

      // Under `-Zbolt-codes`, each notice carries the bolt code Proscala gives it: a type
      // mismatch is upstream's `E007`, `↯/p.1.7`. Without the option, none does.
      supervise:
        temporaryDirectory[soundness.Path on Local].open[Scratch](Read & Write): handle ?=>
          val out: soundness.Path on Local = handle.stem
          val source: Map[Text, Text] = Map(t"mismatch.scala" -> t"val count: Int = \"three\"\n")

          def codes(options: List[Scalac.Option[3.9]]): List[Text] =
            val process = Scalac[3.9](options)(classpath)(source, out)
            process.complete()
            process.notices.to[List].map(_.code.let(_.text).or(t""))

          val coded: List[Text] = codes(List(scalacOptions.boltCodes))
          val uncoded: List[Text] = codes(Nil)

          test(m"A notice carries Proscala's bolt code under -Zbolt-codes"):
            coded

          . assert(_ == List(t"↯/p.1.7"))

          test(m"A notice has no code without -Zbolt-codes"):
            uncoded

          . assert(_ == List(t""))

    // The running JVM's own classpath carries stenography's classes together with its
    // `soundness` export file, so under `import soundness.*` the alias `soundness.Syntax`
    // re-exports `stenography.Syntax` — the same shape as `jacinta.Json` in a REPL session.
    lazy val ownClasspath: LocalClasspath =
      val entries: List[Classpath.Entry.Directory | Classpath.Entry.Jar] =
        LocalClasspath.of(Classloader[Tests.type])()
        . cut(java.io.File.pathSeparator.nn.tt)
        . filter(_ != t"")
        . map: entry =>
            if entry.ends(t".jar") then Classpath.Entry.Jar(entry) else Classpath.Entry.Directory(entry)

      LocalClasspath(entries*)

    lazy val ownReifier = Reifier(ownClasspath)
    val soundnessScope: sci.Set[Designator] = sci.Set(Designator(t"soundness"))
    val syntaxType: Designator = Designator(t"stenography#Syntax")

    test(m"A wildcard-imported prelude's export makes its target direct"):
      ownReifier.imports(soundnessScope, sci.Set()).hasDirect(syntaxType)
    . assert(_ == true)

    test(m"A prelude's export makes the target's companion direct too"):
      ownReifier.imports(soundnessScope, sci.Set()).hasDirect(Designator(t"stenography.Syntax"))
    . assert(_ == true)

    test(m"An exported type renders by its leaf name under the exporting import"):
      Syntax.Simple(syntaxType).text(using ownReifier.imports(soundnessScope, sci.Set()))
    . assert(_ == t"Syntax")

    test(m"Without export resolution the same type stays qualified"):
      Syntax.Simple(syntaxType).text(using Imports(soundnessScope, sci.Set()))
    . assert(_ == t"stenography.Syntax")

    test(m"A scope which declares no exports adds nothing"):
      ownReifier.imports(sci.Set(Designator(t"stenography")), sci.Set()).direct
    . assert(_ == sci.Set[Designator]())

    test(m"An unresolvable scope adds nothing and does not throw"):
      ownReifier.imports(sci.Set(Designator(t"no.such.scope")), sci.Set()).direct
    . assert(_ == sci.Set[Designator]())

  // The cached `lib` directory of the proscala release whose compiler this suite embeds, named
  // by the compiler's own version: any other release's library would mix versions (the newest
  // by name sorts `3.9.1` after `3.10.0`).
  def proscalaLibrary(): Optional[java.nio.file.Path] =
    val home = java.lang.System.getProperty("user.home").nn
    val lib = Paths.get(home, ".cache", "soundness", "proscala", Scalac.version.s, "lib").nn
    if Files.exists(lib.resolve("scala3-library.jar")) then lib else Unset
