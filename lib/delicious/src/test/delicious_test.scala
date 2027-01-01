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

object Tests extends Suite("diagnostics", m"Delicious Tests") uses soundness.threads:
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
      Markup.parse("type mismatch")
    . assert(_ == List(Markup.Textual("type mismatch")))

    test(m"A sym marker parses with its attributes"):
      Markup.parse(t"method ${mark("sym", List("name" -> "act", "full" -> "example.act"), "act")} here")
    . assert(_ == List
        ( Markup.Textual("method "),
          Markup.Symbolic("act", "example.act", Rendition.Default, List(Markup.Textual("act"))),
          Markup.Textual(" here") ))

    test(m"A name marker records whether it is a type name"):
      Markup.parse(mark("name", List("isType" -> "true"), "Elem"))
    . assert(_ == List(Markup.Named(true, Rendition.Default, List(Markup.Textual("Elem")))))

    test(m"An unknown marker kind falls back to a spanned node"):
      Markup.parse(mark("mystery", Nil, "???"))
    . assert(_ == List(Markup.Spanned("mystery", Rendition.Default, List(Markup.Textual("???")))))

    test(m"A tree marker parses to its nodes, without the text that draws them"):
      val leaf = Markup.wrap("node", List("role" -> "propose", "name" -> "puck"), " ▸ propose puck")

      val root =
        Markup.wrap("node", List("role" -> "resolving", "name" -> "Fairy"), t" ■ resolving Fairy\n └─$leaf")

      Markup.parse(Markup.wrap("tree", Nil, root)) match
        case List(tree: Markup.Tree) =>
          tree.nodes.map: node =>
            (node.role, node.name, node.nodes.map { child => (child.role, child.name) })

        case _ =>
          Nil
    . assert(_ == List((Markup.Role.Resolving, "Fairy", List((Markup.Role.Propose, "puck")))))

    test(m"A tree marker's plain text is the tree as it was drawn"):
      val leaf = Markup.wrap("node", List("role" -> "found", "name" -> "Oberon"), " ✓ found Oberon")
      Markup.plain(Markup.wrap("tree", List("omitted" -> "3"), t" ■ resolving Fairy\n └─$leaf"))
    . assert(_ == " ■ resolving Fairy\n └─ ✓ found Oberon")

    test(m"A node with a role nobody knows falls back to a spanned node"):
      Markup.parse(Markup.wrap("node", List("role" -> "dreaming"), "?")).map(_.plain)
    . assert(_ == List("?"))

    test(m"A written attribute's reserved characters survive the round trip"):
      Markup.parse(Markup.wrap("node", List("role" -> "found", "name" -> "50% \uE000 A=B"), "")) match
        case List(node: Markup.Node) => node.name
        case _                       => ""
    . assert(_ == "50% \uE000 A=B")

    test(m"Renditions decode from their wire names"):
      Markup.parse(mark("sym", List("name" -> "act", "style" -> "dcl"), "def act: Int"))
    . assert(_ == List
        ( Markup.Symbolic("act", "", Rendition.Declaration, List(Markup.Textual("def act: Int"))) ))

    test(m"Markers nest, and children keep their order"):
      val inner = mark("sym", List("name" -> "act"), "act")
      Markup.parse(mark("name", Nil, t"method $inner"))
    . assert(_ == List
        ( Markup.Named
            ( false,
              Rendition.Default,
              List
                ( Markup.Textual("method "),
                  Markup.Symbolic("act", "", Rendition.Default, List(Markup.Textual("act"))) )) ))

    test(m"Percent-encoded attribute values decode"):
      Markup.parse(mark("sym", List("name" -> "%003ainit%003a"), "constructor"))
    . assert(_ == List
        ( Markup.Symbolic(":init:", "", Rendition.Default, List(Markup.Textual("constructor"))) ))

    test(m"A stray start marker is dropped"):
      Markup.parse(t"broken ${Start} text")
    . assert(_ == List(Markup.Textual("broken  text")))

    test(m"A stray end marker is dropped"):
      Markup.parse(t"broken ${End} text")
    . assert(_ == List(Markup.Textual("broken  text")))

    test(m"An unterminated marker splices its children into the parent"):
      Markup.parse(t"a ${Start}sym${AttrsSep}name=act${TextSep}nym")
    . assert(_ == List(Markup.Textual("a "), Markup.Textual("nym")))

    test(m"A truncated header is treated as text"):
      Markup.parse(t"a ${Start}sym no header end")
    . assert(_ == List(Markup.Textual("a sym no header end")))

    test(m"Plain text strips all markers"):
      val inner = mark("sym", List("name" -> "act"), "act")
      Markup.plain(t"method ${mark("name", Nil, t"call of $inner")} failed")
    . assert(_ == "method call of act failed")

    test(m"A type marker carries its TASTy payload and placeholders"):
      val placeholder = "0|local-type|Play|1||Play[Int]"
      Markup.parse(mark("type", List("tasty" -> "QUJD", "p" -> placeholder), "Play[Int]"))
    . assert(_ == List
        ( Markup.Typed
            ( "QUJD",
              List(Placeholder(0, Placeholder.Kind.LocalType, "Play", 1, Unset, "Play[Int]")),
              Rendition.Default,
              List(Markup.Textual("Play[Int]")) ) ))

    test(m"A placeholder decodes its six fields"):
      Placeholder.decode("3|skolem|x|0|Test.scala:5|x.type")
    . assert(_ == Placeholder(3, Placeholder.Kind.Skolem, "x", 0, "Test.scala:5", "x.type"))

    test(m"A placeholder with an escaped pipe decodes"):
      Placeholder.decode("1|error|a%007cb|0||a|b")
    . assert(_ == Unset)

    test(m"An escaped pipe within a field decodes to a literal pipe"):
      Placeholder.decode("1|error|a%007cb|0||printed")
    . assert(_ == Placeholder(1, Placeholder.Kind.Error, "a|b", 0, Unset, "printed"))

    test(m"A non-numeric placeholder id is rejected"):
      Placeholder.decode("x|error|a|0||printed")
    . assert(_ == Unset)

    test(m"A placeholder with too few fields is rejected"):
      Placeholder.decode("1|error|a|0|")
    . assert(_ == Unset)

    test(m"An unknown placeholder kind is preserved"):
      Placeholder.decode("1|quantum|a|0||printed")
    . assert(_ == Placeholder(1, Placeholder.Kind.Other("quantum"), "a", 0, Unset, "printed"))

    test(m"A placeholder reference is recognized"):
      Placeholder.reference("⟨scala-diag:42⟩")
    . assert(_ == 42)

    test(m"A non-placeholder literal is not a reference"):
      Placeholder.reference("⟨scala-diag:esc:7⟩")
    . assert(_ == Unset)

    test(m"An escaped literal unescapes"):
      Placeholder.escaped("⟨scala-diag:esc:real text⟩")
    . assert(_ == "real text")

    test(m"A semantic message finds nested type markers"):
      val typed = mark("type", List("tasty" -> "QUJD"), "List[Int]")
      SemanticMessage.parse(t"Found: ${mark("name", Nil, t"value of $typed")}").types.size
    . assert(_ == 1)

    test(m"A message without markers is not marked"):
      SemanticMessage.marked("ordinary message")
    . assert(_ == false)

    test(m"A message with markers is marked"):
      SemanticMessage.marked(mark("sym", Nil, "act"))
    . assert(_ == true)

    test(m"Substitution replaces a placeholder sentinel"):
      val placeholder =
        Placeholder(0, Placeholder.Kind.LocalType, "Local", 0, Unset, "Bad.Local")

      val list = Syntax.Simple(Designator("scala.collection.immutable.List"))
      val syntax =
        Syntax.Application(list, List(Syntax.Primitive("\"⟨scala-diag:0⟩\"")), false)

      Reifier.substitute(syntax, List(placeholder))
    . assert(_ == Syntax.Application
        ( Syntax.Simple(Designator("scala.collection.immutable.List")),
          List(Syntax.Symbolic("Bad.Local")),
          false ))

    test(m"Substitution unescapes an escaped genuine literal"):
      Reifier.substitute(Syntax.Primitive("\"⟨scala-diag:esc:x⟩\""), Nil)
    . assert(_ == Syntax.Primitive("\"x\""))

    test(m"Substitution leaves other primitives alone"):
      Reifier.substitute(Syntax.Primitive("42"), Nil)
    . assert(_ == Syntax.Primitive("42"))

    // Payloads captured from a semdiag compiler run over:
    //   object Bad:
    //     class Local
    //     val xs: List[String] = List(1.5)
    //     def f: Option[Int] = List(new Local)
    // TASTy is version-locked (28.9-0, the stable 3.9.0 release), so these decode under any
    // compiler built from the 3.9.0-final-based stream.
    val stringPayload: Text =
      "XKGrH5yJgJpTY2FsYSAzLjkuMC1SQzYtcHJvcGVuc2l2ZQAadmNlJOIHAAAAAAAAAACeAYRBU1RzAYZTdHJpbmcBhGphdmEBhGxhbmcCgoKDgIR1gUCE"

    val placeholderPayload: Text =
      "XKGrH5yJgJpTY2FsYSAzLjkuMC1SQzYtcHJvcGVuc2l2ZQDQKNr7HmsuAAAAAAAAAADGAYRBU1RzAYRMaXN0AYVzY2FsYQGKY29sbGVjdGlvbgKCgoMBiWltbXV0YWJsZQKChIUBkuKfqHNjYWxhLWRpYWc6MOKfqYCIoYZ1gUCGSoc="

    proscalaLibrary().let: lib =>
      val jars = List("scala-library.jar", "scala3-library.jar").map(lib.resolve(_).nn)
      val classpath =
        LocalClasspath(jars.map { jar => Classpath.Entry.Jar(Universal.toString(jar)) }*)
      lazy val reifier = Reifier(classpath)
      given Imports = Imports.empty

      test(m"A pickled type payload reifies to a stenography rendering"):
        reifier.syntax(Markup.Typed(stringPayload, Nil, Rendition.Default, Nil)).let(_.text)
      . assert(_ == "java.lang.String")

      test(m"A placeholder payload reifies with its placeholder substituted"):
        val placeholder =
          Placeholder(0, Placeholder.Kind.LocalType, "Local", 0, "Bad.scala:2", "Bad.Local")

        reifier.syntax(Markup.Typed(placeholderPayload, List(placeholder), Rendition.Default, Nil))
        . let(_.text)
      . assert(_ == "scala.collection.immutable.List[Bad.Local]")

      test(m"An unpicklable payload degrades to Unset"):
        reifier.syntax(Markup.Typed("bm90IHRhc3R5", Nil, Rendition.Default, Nil))
      . assert(_ == Unset)

      test(m"A marked message renders types through stenography"):
        val typed = mark("type", List("tasty" -> stringPayload), "printed")
        SemanticMessage.parse(t"Required: $typed").render(reifier)
      . assert(_ == "Required: java.lang.String")

      test(m"A styled rendering preserves the visible text"):
        val code = mark("code", Nil, "List(1.5)")
        val typed = mark("type", List("tasty" -> stringPayload), "printed")
        delicious.teletype(SemanticMessage.parse(t"Tree: $code has type $typed"))(reifier).plain
      . assert(_ == "Tree: List(1.5) has type java.lang.String")

      test(m"A code sample is syntax-highlighted, not plain"):
        val code = mark("code", Nil, "val x = 42")
        delicious.teletype(SemanticMessage.parse(t"code: $code"))(reifier)
      . assert(_ != e"code: val x = 42")

      test(m"Compiler styling is stripped before highlighting"):
        val code = mark("code", Nil, t"${Esc}[33m1.5d${Esc}[0m")
        delicious.teletype(SemanticMessage.parse(t"Tree: $code"))(reifier).plain
      . assert(_ == "Tree: 1.5d")

      // End-to-end through the embedded compiler. Feature-detecting: a compiler
      // without semdiag (releases up to p5) produces no markup, and only the
      // fallback invariants are asserted.
      supervise:
        temporaryDirectory[soundness.Path on Local].open[Scratch](Read & Write): handle ?=>
          val out: soundness.Path on Local = handle.stem

          val source: Text =
            """|object Bad:
                |  class Local
                |  val xs: List[String] = List(new Local)
                |""".stripMargin

          val process =
            Scalac[3.9](List(scalacOptions.semanticDiagnostics))
              (classpath)(Map("bad.scala" -> source), out)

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
              marked.map { notice => notice.markup.let(SemanticMessage.parse(_)).let(_.render(reifier)).or("") }
              . join("\n")
            . assert { rendered =>
                // `java.lang.String` (not the compiler-printed `String`) proves the type
                // came through stenography; `Bad.Local` proves placeholder substitution.
                rendered.subsumes("java.lang.String") && rendered.subsumes("Bad.Local")
              }

      // A macro's message is text the compiler passes on as it was written, markers and
      // all: Frontier's explanation of a contextual value nobody provides is a tree when the
      // notice arrives, and the same tree drawn in text for whoever reads the message.
      supervise:
        temporaryDirectory[soundness.Path on Local].open[Scratch](Read & Write): handle ?=>
          val out: soundness.Path on Local = handle.stem

          val source: Text =
            // The explanation is of the innermost value that is missing: the `Fairy`.
            """|package wood
                |import frontier.context.explainMissingContext
                |trait Fairy
                |class Bower(using val fairy: Fairy)
                |object Wood:
                |  given bower: (fairy: Fairy) => Bower = Bower()
                |  val titania: Bower = summon[Bower]
                |""".stripMargin

          val options: List[Scalac.Option[3.9]] =
            List
              ( scalacOptions.semanticDiagnostics,
                Scalac.Option[3.9]("-Zdiagnostic-givens"),
                Scalac.Option[3.9]("-experimental") )

          val process = Scalac[3.9](options)(ownClasspath)(Map("wood.scala" -> source), out)
          process.complete()
          val notices = process.notices.to[List].filter(_.importance == Compiler.Importance.Error)

          def outline(node: Markup.Node): Text =
            val inner = if node.nodes.nil then "" else node.nodes.map(outline).join("[", " ", "]")
            t"${node.role.word}:${node.name}$inner"

          test(m"A missing contextual value's explanation arrives as a tree"):
            notices.bind: notice =>
              notice.markup.let(SemanticMessage.parse(_)).lay(Nil)(_.trees).bind(_.nodes).map(outline)
          . assert(_ == List("resolving:wood.Fairy"))

          test(m"The same explanation's plain message draws the tree in text"):
            notices.map(_.message).join("\n")
          . assert: message =>
              message.subsumes("\n\n ■ resolving wood.Fairy\n") && !SemanticMessage.marked(message)

      // Under `-Zbolt-codes`, each notice carries the bolt code Proscala gives it: a type
      // mismatch is upstream's `E007`, `↯/p.1.7`. Without the option, none does.
      supervise:
        temporaryDirectory[soundness.Path on Local].open[Scratch](Read & Write): handle ?=>
          val out: soundness.Path on Local = handle.stem
          val source: Map[Text, Text] = Map("mismatch.scala" -> "val count: Int = \"three\"\n")

          def codes(options: List[Scalac.Option[3.9]]): List[Text] =
            val process = Scalac[3.9](options)(classpath)(source, out)
            process.complete()
            process.notices.to[List].map(_.code.let(_.text).or(""))

          val coded: List[Text] = codes(List(scalacOptions.boltCodes))
          val uncoded: List[Text] = codes(Nil)

          test(m"A notice carries Proscala's bolt code under -Zbolt-codes"):
            coded

          . assert(_ == List("↯/p.1.7"))

          test(m"A notice has no code without -Zbolt-codes"):
            uncoded

          . assert(_ == List(""))

    // The running JVM's own classpath carries stenography's classes together with its
    // `soundness` export file, so under `import soundness.*` the alias `soundness.Syntax`
    // re-exports `stenography.Syntax` — the same shape as `jacinta.Json` in a REPL session.
    lazy val ownClasspath: LocalClasspath =
      val entries: List[Classpath.Entry.Directory | Classpath.Entry.Jar] =
        LocalClasspath.of(Classloader[Tests.type])()
        . cut(java.io.File.pathSeparator.nn)
        . filter(_ != "")
        . map: entry =>
            if entry.ends(".jar") then Classpath.Entry.Jar(entry) else Classpath.Entry.Directory(entry)

      LocalClasspath(entries*)

    lazy val ownReifier = Reifier(ownClasspath)
    val soundnessScope: sci.Set[Designator] = sci.Set(Designator("soundness"))
    val syntaxType: Designator = Designator("stenography#Syntax")

    test(m"A wildcard-imported prelude's export makes its target direct"):
      ownReifier.imports(soundnessScope, sci.Set()).hasDirect(syntaxType)
    . assert(_ == true)

    test(m"A prelude's export makes the target's companion direct too"):
      ownReifier.imports(soundnessScope, sci.Set()).hasDirect(Designator("stenography.Syntax"))
    . assert(_ == true)

    test(m"An exported type renders by its leaf name under the exporting import"):
      Syntax.Simple(syntaxType).text(using ownReifier.imports(soundnessScope, sci.Set()))
    . assert(_ == "Syntax")

    test(m"Without export resolution the same type stays qualified"):
      Syntax.Simple(syntaxType).text(using Imports(soundnessScope, sci.Set()))
    . assert(_ == "stenography.Syntax")

    test(m"A scope which declares no exports adds nothing"):
      ownReifier.imports(sci.Set(Designator("stenography")), sci.Set()).direct
    . assert(_ == sci.Set[Designator]())

    test(m"An unresolvable scope adds nothing and does not throw"):
      ownReifier.imports(sci.Set(Designator("no.such.scope")), sci.Set()).direct
    . assert(_ == sci.Set[Designator]())

  // The cached `lib` directory of the proscala release whose compiler this suite embeds, named
  // by the compiler's own version: any other release's library would mix versions (the newest
  // by name sorts `3.9.1` after `3.10.0`).
  def proscalaLibrary(): Optional[java.nio.file.Path] =
    val home = java.lang.System.getProperty("user.home").nn
    val lib = Paths.get(home, ".cache", "soundness", "proscala", Scalac.version, "lib").nn
    if Files.exists(lib.resolve("scala3-library.jar")) then lib else Unset
