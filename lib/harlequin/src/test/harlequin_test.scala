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
package harlequin

import scala.language.dynamics

import soundness.*

// The `soundness` wildcard publishes `honeycomb.Fragment`, which outranks this package's own
// `Fragment` from another file; the by-name import restores it.
import harlequin.Fragment

import ambience.systems.javaBaseSystem
import proscenium.dysasymptotics.linearSize
import harlequin.SourceCode.{Accent, Token}

// A top-level definition, for the qualified name of a completion: its `$package` carrier is
// its package.
val topLevelProbe: Int = 1

// A `Dynamic` type with a `Completable` companion, exercising the dynamic-completions route: its
// valid member names are not symbols, so only the companion can offer them. The companion is
// found from the receiver's type at the caret and loaded reflectively from this test module's
// own classes.
object Creature extends Completable:
  def completions(using quotes: scala.quoted.Quotes)
    ( receiver: quotes.reflect.TypeRepr, prefix: Text )
  :   List[prophesy.Completion] =

    import quotes.reflect.*

    proscenium.List("habitat", "diet").map: name =>
      prophesy.Completion(name, prophesy.Completion.Kind.Term, Syntax(TypeRepr.of[Text]))

trait Creature extends Dynamic:
  def selectDynamic(name: String): Text = ""

object Tests extends Suite("highlighting", m"Harlequin Tests"):
  def run(): Unit =
    val snippet = "val xs = List(1, 2, 3)"

    def typeOf(tokens: List[Token], text: Text): Optional[Text] =
      tokens.seek(_.text == text).let: token =>
        token.meta.let(_.tpe.qualified)

    // A missing `Inspectable` is never a compile error — `derived` always succeeds and
    // substitutes a marked `toString`, `Showable` or `Encodable` rendering — so coverage can
    // only be held in place by asserting on the renderings themselves.
    suite(m"Native-rendering coverage"):
      test(m"harlequin's types inspect natively"):
        Inspectable.fallbacks
         ( Token("val", Accent.Keyword).inspect,
           Token("xs", Accent.Term, role = Token.Role.Binding).inspect )
      . assert(_ == Nil)

      test(m"a token inspects with all of its state"):
        Token("val", Accent.Keyword).inspect
      . assert: shown =>
          shown == Text("Token(text:\"val\" ╱ accent:Keyword ╱ meta:○ ╱ span:⟪∅⟫ ╱ role:○ ╱ sort:○ ╱ qualities:○)")

      test(m"a name inspects with its sort and its qualities"):
        Token
          ( "proof", Accent.Term, role = Token.Role.Binding, sort = Token.Sort.Val,
            qualities = Set(Token.Quality.Local, Token.Quality.Erased) )
        . inspect
      . assert: shown =>
          shown == Text("Token(text:\"proof\" ╱ accent:Term ╱ meta:○ ╱ span:⟪∅⟫ ╱ role:｢Binding｣ ╱ sort:｢Val｣ ╱ qualities:｢Erased, Local｣)")

    test(m"tokenized highlighting attaches no type metadata"):
      Scala.highlight(snippet).lines.to[List].flat.map(_.meta).sift[Token.Meta]
    .assert(_ == Nil)

    test(m"tokenized highlighting survives expressions nested deeper than ten"):
      Scala.highlight("val sum: Int = 1 + 2 + 3 + 4 + 5 + 6 + 7 + 8 + 9 + 10 + 11 + 12")
      . lines.to[List].flat.count(_.text == "+")
    .assert(_ == 11)

    test(m"each token carries its line and column position"):
      val tokens = Scala.highlight("val n =\n  List").lines.to[List].flat

      tokens.map: token =>
        (token.text, token.span.startLine.lay(-1)(_.n0), token.span.startColumn.lay(-1)(_.n0))
    .assert(_.has(("List", 1, 2)))

    // The tokens are split into lines in one pass (#2989).
    suite(m"Lines"):
      def widths(source: Text): List[Int] =
        Scala.highlight(source).lines.to[List].map(_.map(_.text.length).fold(0)(_ + _))

      test(m"a blank line between two lines is a line of its own"):
        widths("val dawn = 1\n\nval dusk = 2")
      . assert(_ == List(12, 0, 12))

      test(m"what follows a final newline is a last line, which is empty"):
        widths("val dawn = 1\nval dusk = 2\n")
      . assert(_ == List(12, 12, 0))

      test(m"a source of one line with no newline is one line"):
        widths("val dawn = 1")
      . assert(_ == List(12))

      test(m"a long source has a line for each of its lines"):
        val source = (1 to 5000).to(List).map { index => t"val dawn$index = $index" }.join("\n")
        val code = Scala.highlight(source)
        val lines = code.lines.to[List].map(_.map(_.text).join)
        (lines.count(_ => true), lines.has("val dawn1 = 1"), lines.has("val dawn5000 = 5000"))
      . assert(_ == (5000, true, true))

    // The binding/usage tagging runs on the parser output alone, so it is
    // exercised by the tokenized (no-typer) path. `tagOf` reads the accent and role (as
    // their rendered names) of the first token whose text matches.
    def tagOf(source: Text, word: Text)(using Highlight): (Text, Text) =
      Scala.highlight(source).lines.to[List].flat.seek(_.text == word).lay(("", "")): token =>
        (token.accent.show, token.role.lay("")(_.show))

    test(m"a val name is a term binding"):
      tagOf("val alpha = 1", "alpha")
    .assert(_ == ("term", "binding"))

    test(m"a term usage is a term reference"):
      tagOf("val beta = gamma", "gamma")
    .assert(_ == ("term", "usage"))

    test(m"a type usage is a typal usage"):
      tagOf("val n: List = xs", "List")
    .assert(_ == ("typal", "usage"))

    test(m"a tuple-pattern val binds each name as a term"):
      val source = "val (aa, bb) = pair"
      (tagOf(source, "aa"), tagOf(source, "bb"))
    .assert(_ == (("term", "binding"), ("term", "binding")))

    test(m"a case-clause pattern binder is a term binding"):
      tagOf("val qq = nums.map { case xx => xx }", "xx")
    .assert(_ == ("term", "binding"))

    test(m"a for-comprehension binder is a term binding"):
      val source = "val qq = for cc <- items yield cc"
      (tagOf(source, "cc"), tagOf(source, "items"))
    .assert(_ == (("term", "binding"), ("term", "usage")))

    test(m"a defined type parameter is a typal binding"):
      tagOf("def gg[TT](vv: TT) = vv", "TT")
    .assert(_ == ("typal", "binding"))

    test(m"a value parameter is a term binding"):
      tagOf("def gg[TT](vv: TT) = vv", "vv")
    .assert(_ == ("term", "binding"))

    // Soft keywords are identifiers to the scanner: the parse tree says which are keywords.
    suite(m"Soft keywords"):
      test(m"extension before a parameter is a keyword"):
        tagOf("extension (left: Text) def twice: Text = left+left", "extension")
      . assert(_ == ("keyword", ""))

      test(m"extension before a type parameter is a keyword"):
        tagOf("extension [value](list: List[value]) def second: value = list(1)", "extension")
      . assert(_ == ("keyword", ""))

      test(m"consume before a parameter is a modifier, and binds nothing"):
        val source = "def drain(consume buffer: Buffer^): Unit = ()"
        (tagOf(source, "consume"), tagOf(source, "buffer"))
      . assert(_ == (("modifier", ""), ("term", "binding")))

      test(m"update before a method is a modifier"):
        tagOf("class Cell extends Mutable { update def set(value: Int): Unit = () }", "update")
      . assert(_ == ("modifier", ""))

      test(m"an erased parameter's modifier is a modifier"):
        tagOf("def prove(erased proof: Proof): Unit = ()", "erased")
      . assert(_ == ("modifier", ""))

      test(m"an inline parameter's modifier is a modifier"):
        tagOf("inline def scale(inline factor: Int): Int = factor", "inline")
      . assert(_ == ("modifier", ""))

      test(m"inline before a matched identifier is a modifier"):
        tagOf("inline def kind(act: Int): Int = inline act match { case _ => 1 }", "act")
      . assert(_ == ("term", "binding"))

      test(m"derives is a keyword"):
        tagOf("case class Point(x: Int, y: Int) derives Discernible", "derives")
      . assert(_ == ("keyword", ""))

      test(m"as in an import is a keyword"):
        tagOf("import scala.collection.mutable as scm", "as")
      . assert(_ == ("keyword", ""))

      test(m"as in an import selector is a keyword"):
        tagOf("import scala.collection.{mutable as scm}", "as")
      . assert(_ == ("keyword", ""))

      test(m"as naming a context bound is a keyword"):
        tagOf("def least[value: Ordering as ordering](left: value): value = left", "as")
      . assert(_ == ("keyword", ""))

      test(m"using in a parameter clause is a modifier"):
        tagOf("def run(using Monitor): Unit = ()", "using")
      . assert(_ == ("modifier", ""))

      test(m"using in an argument clause is a modifier"):
        tagOf("val result = run(using monitor)", "using")
      . assert(_ == ("modifier", ""))

      test(m"end of an end marker is a keyword"):
        tagOf("def run(using Monitor): Unit =\n  ()\nend run", "end")
      . assert(_ == ("keyword", ""))

      test(m"a value called extension is a term"):
        tagOf("val extension = 1", "extension")
      . assert(_ == ("term", "binding"))

      test(m"an argument called as is a term"):
        tagOf("val scenes = list.map(as)", "as")
      . assert(_ == ("term", "usage"))

      test(m"an operand called end is a term"):
        tagOf("val last = end + 1", "end")
      . assert(_ == ("term", "usage"))

      test(m"a value called consume is a term"):
        tagOf("val consume = 1", "consume")
      . assert(_ == ("term", "binding"))

      test(m"consume is a parameter's name where no feature makes it a modifier"):
        given Highlight = new Highlight:
          def depth: Highlight.Depth = Highlight.Depth.Tokenized
          def compilation: Optional[Highlight.Compilation] = Unset
          override def features: List[Text] = Nil

        tagOf("def drain(consume: Buffer): Unit = ()", "consume")
      . assert(_ == ("term", "binding"))

    suite(m"Captures"):
      test(m"each name in a capture set is a capture, and its type is not"):
        val source = "val scene: Scene^{lights, curtain} = stage.scene"

        ( tagOf(source, "lights"), tagOf(source, "curtain"), tagOf(source, "Scene"),
          tagOf(source, "stage") )
      . assert: tags =>
          tags == (("term", "capture"), ("term", "capture"), ("typal", "usage"),
              ("term", "usage"))

      test(m"a selected capture's last name is a capture"):
        tagOf("val scene: Scene^{stage.lights} = stage.scene", "lights")
      . assert(_ == ("term", "capture"))

      test(m"a capture before a function's result is a capture"):
        tagOf("val cue: Actor -> {prompter} Line = speak", "prompter")
      . assert(_ == ("term", "capture"))

      test(m"a name in a capture set of one is a capture"):
        tagOf("val scene: Scene^{lights} = stage.scene", "lights")
      . assert(_ == ("term", "capture"))

      test(m"a read-only capture is a capture"):
        tagOf("val scene: Scene^{lights.rd, curtain} = stage.scene", "lights")
      . assert(_ == ("term", "capture"))

      test(m"an empty capture set still highlights"):
        tagOf("val scene: Scene^{} = stage.scene", "Scene")
      . assert(_ == ("typal", "usage"))

      test(m"a name after the capture set is a usage again"):
        tagOf("val scene: Scene^{lights} = curtain", "curtain")
      . assert(_ == ("term", "usage"))

      test(m"braces without capture checking hold no captures"):
        given Highlight = new Highlight:
          def depth: Highlight.Depth = Highlight.Depth.Tokenized
          def compilation: Optional[Highlight.Compilation] = Unset
          override def features: List[Text] = Nil

        tagOf("val scene = stage.map { lights => lights }", "lights")
      . assert(_ == ("term", "binding"))

    // What a name is, and the modifiers it has, are read from the parse alone: no compilation
    // is configured for any of these. `sortOf` and `qualitiesOf` read the first token spelt as
    // `word`.
    def tokensOf(source: Text)(using Highlight): List[Token] =
      Scala.highlight(source).lines.to[List].flat

    def sortOf(source: Text, word: Text)(using Highlight): Text =
      tokensOf(source).seek(_.text == word).let(_.sort).lay("")(_.show)

    // The qualities of the first token spelt as `word`, in the order of their declaration.
    def shown(token: Token): Text =
      Token.Quality.all.filter(token.qualities.has(_)).map(_.show).join(" ")

    def qualitiesOf(source: Text, word: Text)(using Highlight): Text =
      tokensOf(source).seek(_.text == word).lay("")(shown)

    suite(m"Sorts"):
      test(m"each name of a package clause is a package"):
        val source = "package verona.feud\nclass Feud"
        (sortOf(source, "verona"), sortOf(source, "feud"))
      . assert(_ == ("package", "package"))

      test(m"a class is a class, and its type parameter a type parameter"):
        val source = "class Feud[house](val heir: house)"
        (sortOf(source, "Feud"), sortOf(source, "house"))
      . assert(_ == ("class", "typeparameter"))

      test(m"a trait is a trait"):
        sortOf("trait Oath", "Oath")
      . assert(_ == "trait")

      test(m"an enumeration is an enum"):
        sortOf("enum Faction:\n  case Montague, Capulet", "Faction")
      . assert(_ == "enum")

      test(m"each of the cases an enumeration lists together is an enum case"):
        val source = "enum Faction:\n  case Montague, Capulet"
        (sortOf(source, "Montague"), sortOf(source, "Capulet"))
      . assert(_ == ("enumcase", "enumcase"))

      test(m"a case with parameters is an enum case"):
        sortOf("enum Faction:\n  case Exiled(city: Int)", "Exiled")
      . assert(_ == "enumcase")

      test(m"a case alone is an enum case"):
        sortOf("enum Faction:\n  case Prince", "Prince")
      . assert(_ == "enumcase")

      test(m"an object is an object"):
        sortOf("object Tomb", "Tomb")
      . assert(_ == "object")

      test(m"a type alias is a type"):
        sortOf("type Kin = Int", "Kin")
      . assert(_ == "type")

      test(m"an opaque type is an opaque type"):
        sortOf("opaque type Vial = Int", "Vial")
      . assert(_ == "opaquetype")

      test(m"a val is a val, and a var a var"):
        (sortOf("val dagger = 1", "dagger"), sortOf("var poison = 2", "poison"))
      . assert(_ == ("val", "var"))

      test(m"a method is a def, and its parameter a parameter"):
        val source = "def duel(blade: Int): Int = blade"
        (sortOf(source, "duel"), sortOf(source, "blade"))
      . assert(_ == ("def", "parameter"))

      test(m"a given value is a given"):
        sortOf("given truce: Oath = Oath()", "truce")
      . assert(_ == "given")

      test(m"a given is not lazy for the parser's having made it so"):
        qualitiesOf("given truce: Oath = Oath()", "truce")
      . assert(_ == "given")

      test(m"a given with parameters is a given"):
        sortOf("given pact: (oath: Oath) => Truce = Truce()", "pact")
      . assert(_ == "given")

      test(m"a given with a body is a given"):
        sortOf("given peace: Oath with\n  def sworn: Int = 1", "peace")
      . assert(_ == "given")

      test(m"a method of an extension is an extension, and its receiver a parameter"):
        val source = "extension (count: Int) def allies: Int = count"
        (sortOf(source, "allies"), sortOf(source, "count"))
      . assert(_ == ("extension", "parameter"))

      test(m"a method within an extension's method is a def"):
        sortOf("extension (count: Int) def allies: Int =\n  def kin: Int = 1\n  kin", "kin")
      . assert(_ == "def")

      test(m"a name bound by a case is a val"):
        sortOf("val friar = romeo match { case monk => monk }", "monk")
      . assert(_ == "val")

      test(m"a name bound with an at sign is a val"):
        sortOf("val friar = romeo match { case monk @ Some(_) => monk }", "monk")
      . assert(_ == "val")

      test(m"each name of a pattern's val is a val, and of a pattern's var a var"):
        (sortOf("val (romeo, juliet) = pair", "juliet"), sortOf("var (romeo, juliet) = pair", "juliet"))
      . assert(_ == ("val", "var"))

      test(m"a usage has no sort from the parse"):
        sortOf("val friar = romeo", "romeo")
      . assert(_ == "")

      test(m"a keyword has no sort"):
        sortOf("val friar = romeo", "val")
      . assert(_ == "")

    suite(m"Qualities"):
      val court =
        """|class Court(tracked val seat: Int) extends Mutable:
            |  erased val proof: Int = 1
            |  update def decree(law: Int): Unit = ()
            |  consume def dissolve(): Unit = ()
            |  lazy val dawn: Int = 2
            |  inline def swift: Int = 3
            |  infix def versus(other: Int): Int = other
            |""".stripMargin

      test(m"an erased value has the quality on its name and on the word"):
        (qualitiesOf(court, "proof"), qualitiesOf(court, "erased"))
      . assert(_ == ("erased", "erased"))

      test(m"a tracked parameter has the quality on its name and on the word"):
        (qualitiesOf(court, "seat"), qualitiesOf(court, "tracked"))
      . assert(_ == ("tracked", "tracked"))

      test(m"an update method has the quality on its name and on the word"):
        (qualitiesOf(court, "decree"), qualitiesOf(court, "update"))
      . assert(_ == ("update", "update"))

      test(m"a consume method has the quality on its name and on the word"):
        (qualitiesOf(court, "dissolve"), qualitiesOf(court, "consume"))
      . assert(_ == ("consume", "consume"))

      test(m"an into parameter has the quality on its name and on the word"):
        val source = "def crown(heir: into[Heir]): Unit = ()"
        (qualitiesOf(source, "heir"), qualitiesOf(source, "into"))
      . assert(_ == ("into", "into"))

      test(m"an into trait has the quality on its name and on the word"):
        val source = "into trait Herald"
        (qualitiesOf(source, "Herald"), qualitiesOf(source, "into"), tagOf(source, "into")(0))
      . assert(_ == ("into", "into", "modifier"))

      test(m"lazy, inline and infix are qualities of what they are written on"):
        (qualitiesOf(court, "dawn"), qualitiesOf(court, "swift"), qualitiesOf(court, "versus"))
      . assert(_ == ("lazy", "inline", "infix"))

      test(m"a hard modifier's word has its quality"):
        (qualitiesOf(court, "lazy"), qualitiesOf("abstract class Prince", "abstract"))
      . assert(_ == ("lazy", "abstract"))

      test(m"abstract, open and transparent are qualities of a class or a trait"):
        ( qualitiesOf("abstract class Prince", "Prince"), qualitiesOf("open class House", "House"),
          qualitiesOf("transparent trait Kin", "Kin") )
      . assert(_ == ("abstract", "open", "transparent"))

      test(m"a parameter of a using clause is given, and so is the word"):
        val source = "def swear(using oath: Oath): Unit = ()"
        (qualitiesOf(source, "oath"), qualitiesOf(source, "using"), sortOf(source, "oath"))
      . assert(_ == ("given", "given", "parameter"))

      test(m"the word given has its quality"):
        qualitiesOf("given truce: Oath = Oath()", "given")
      . assert(_ == "given")

      test(m"a definition within a block is local, and a member or a parameter is not"):
        val source = "class Feud:\n  def duel(blade: Int): Int =\n    val wound = blade\n    wound"
        (qualitiesOf(source, "wound"), qualitiesOf(source, "duel"), qualitiesOf(source, "blade"))
      . assert(_ == ("local", "", ""))

      test(m"a member of a class within a block is not local"):
        val source = "def duel: Int =\n  class Second:\n    val blade = 1\n  2"
        (qualitiesOf(source, "Second"), qualitiesOf(source, "blade"))
      . assert(_ == ("local", ""))

      test(m"a name bound by a case is local"):
        qualitiesOf("val friar = romeo match { case monk => monk }", "monk")
      . assert(_ == "local")

      test(m"a var and an opaque type have no quality for being so"):
        (qualitiesOf("var poison = 2", "poison"), qualitiesOf("opaque type Vial = Int", "Vial"))
      . assert(_ == ("", ""))

      test(m"a modifier which names no quality has none"):
        qualitiesOf("private val dagger = 1", "private")
      . assert(_ == "")

      test(m"a word read as a modifier in source which does not parse has its quality"):
        qualitiesOf("def prove(erased proof: Proof", "erased")
      . assert(_ == "erased")

    test(m"typechecked highlighting resolves the type of a val"):
      given Scalac[3.8, Toolchain.Universe.Classfile] = Scalac[3.8](Nil)
      given LocalClasspath = LocalClasspath.of(Classloader[Tests.type])
      import highlighting.typecheckedScala

      typeOf(Scala.highlight(snippet).lines.to[List].flat.to[List], "xs").or("")
    .assert { rendered => rendered.subsumes("List") && rendered.subsumes("Int") }

    // Within a warm compiler session, a snippet is typed against what the session has compiled:
    // `Earlier` is on no classpath, only in the session's symbol table.
    test(m"session highlighting types a snippet against the session's compiles"):
      given (Compiler.Event is Loggable) = Loggable.silent[Compiler.Event]
      // A front end is the compiler's own values, so the session's compiler is the suite's.
      given Scalac.Loading = Scalac.Loading.Shared
      import strategies.throwUnsafely

      Scalac[3.8](Nil).on(LocalClasspath.of(Classloader[Tests.type])).session:
        compilation.compile(Map("earlier.scala" -> "object Earlier:\n  val number: Int = 1\n"))
        given Scalac.Session.Frontend = compilation.frontend
        import highlighting.sessionScala

        val first = Scala.highlight("val later = Earlier.number")
        val second = Scala.highlight("val again = List(Earlier.number)")

        ( first.diagnostics.size,
          typeOf(first.lines.to[List].flat.to[List], "later").or(""),
          typeOf(second.lines.to[List].flat.to[List], "again").or("") )
    .assert: (errors, later, again) =>
      errors == 0 && later.subsumes("Int") && again.subsumes("List") && again.subsumes("Int")

    // What the typer knows of a name refines what the parse said of it, and a use has what its
    // binding has. `each` gives the sort and the qualities of every token spelt as `word`, in
    // the order of the source.
    def each(tokens: List[Token], word: Text): List[Text] =
      tokens.filter(_.text == word).map: token =>
        t"${token.sort.lay("")(_.show)}:${shown(token)}"

    suite(m"Sorts and qualities from the typer"):
      val feud =
        """|class Feud(val heir: Int):
            |  lazy val dawn: Int = heir
            |  inline def swift: Int = dawn
            |  var poison: Int = 0
            |  def duel(blade: Int): Int =
            |    val wound = blade + swift
            |    wound
            |
            |trait Oath
            |object Tomb
            |given truce: Oath = new Oath {}
            |extension (count: Int) def allies: Int = count
            |type Kin = Int
            |
            |enum Faction:
            |  case Montague, Capulet
            |
            |def verona[house](kin: Kin, feud: Feud)(using oath: Oath): house =
            |  feud.poison = 3.allies
            |  Tomb.toString
            |  truce.toString
            |  Faction.Montague.toString
            |  List(feud.dawn, feud.swift, feud.poison, feud.duel(kin)).toString
            |  ???
            |""".stripMargin

      def typed(source: Text): List[Token] =
        given Scalac[3.8, Toolchain.Universe.Classfile] = Scalac[3.8](Nil)
        given LocalClasspath = LocalClasspath.of(Classloader[Tests.type])
        import highlighting.typecheckedScala

        Scala.highlight(source).lines.to[List].flat

      val tokens: List[Token] = typed(feud)

      test(m"the fixture has no errors"):
        given Scalac[3.8, Toolchain.Universe.Classfile] = Scalac[3.8](Nil)
        given LocalClasspath = LocalClasspath.of(Classloader[Tests.type])
        import highlighting.typecheckedScala

        Scala.highlight(feud).diagnostics.map(_.message)
      . assert(_.nil)

      test(m"a use of a lazy val has its binding's sort and qualities"):
        each(tokens, "dawn")
      . assert(_ == List("val:lazy", "val:lazy", "val:lazy"))

      test(m"a use of an inline method has its binding's sort and qualities"):
        each(tokens, "swift")
      . assert(_ == List("def:inline", "def:inline", "def:inline"))

      test(m"a use of a var is a var"):
        each(tokens, "poison")
      . assert(_ == List("var:", "var:", "var:"))

      test(m"a use of a parameter is a parameter"):
        each(tokens, "blade")
      . assert(_ == List("parameter:", "parameter:"))

      test(m"a use of a local value is local"):
        each(tokens, "wound")
      . assert(_ == List("val:local", "val:local"))

      test(m"a use of a class is a class, and of a trait a trait"):
        (each(tokens, "Feud"), each(tokens, "Oath"))
      . assert(_ == (List("class:", "class:"), List("trait:", "trait:", "trait:", "trait:")))

      test(m"a use of an object is an object"):
        each(tokens, "Tomb")
      . assert(_ == List("object:", "object:"))

      test(m"a use of a given is a given"):
        each(tokens, "truce")
      . assert(_ == List("given:given", "given:given"))

      test(m"a use of an extension's method is an extension"):
        each(tokens, "allies")
      . assert(_ == List("extension:", "extension:"))

      test(m"a use of a type alias is a type"):
        each(tokens, "Kin")
      . assert(_ == List("type:", "type:"))

      test(m"a use of an enumeration is an enum, and of its case an enum case"):
        (each(tokens, "Faction"), each(tokens, "Montague"))
      . assert(_ == (List("enum:", "enum:"), List("enumcase:", "enumcase:")))

      test(m"a use of a type parameter is a type parameter"):
        each(tokens, "house")
      . assert(_ == List("typeparameter:", "typeparameter:"))

      test(m"a use of a using parameter is a given parameter"):
        each(tokens, "oath")
      . assert(_ == List("parameter:given"))

      test(m"a name from the classpath is of a library"):
        (each(tokens, "List"), each(tokens, "toString").to[Set].to[List])
      . assert(_ == (List("val:library"), List("def:library")))

      test(m"a name of the source is not of a library"):
        tokens.filter(_.text == "Feud").exists(_.qualities.has(Token.Quality.Library))
      . assert(!_)

      test(m"a deprecated definition and its use are deprecated"):
        val source = "@deprecated(\"exiled\", \"1597\") def banish: Int = 1\nval exile = banish"
        typed(source).filter(_.text == "banish").map(_.qualities.has(Token.Quality.Deprecated))
      . assert(_ == List(true, true))

      test(m"a value whose type is a capability is a capability"):
        val source =
          "import language.experimental.captureChecking\n"
          + "class Crown extends caps.SharedCapability\n"
          + "def reign(crown: Crown): Crown = crown"

        typed(source).filter(_.text == "crown").map(_.qualities.has(Token.Quality.Capability))
      . assert(_ == List(true, true))

      val court =
        """|import caps.*
            |import Conversion.into
            |
            |class Proof
            |class Court(tracked val seat: Int) extends Mutable:
            |  private var laws: Int = 0
            |  update def decree(law: Int): Unit = laws = law
            |  consume def dissolve(): Unit = ()
            |
            |def weigh(erased proof: Proof): Int = 1
            |def crown(heir: into[Proof]): Proof = heir
            |
            |def judge(erased proof: Proof, court: Court^): Int =
            |  court.decree(court.seat)
            |  court.dissolve()
            |  weigh(proof)
            |""".stripMargin

      // The words are modifiers under the language features the compiler is given.
      def featured(source: Text): SourceCode =
        import scalacOptions.language.experimental.{captureChecking, erasedDefinitions, modularity}

        given Scalac[3.6, Toolchain.Universe.Classfile] =
          Scalac[3.6](List(captureChecking, erasedDefinitions, modularity))

        given LocalClasspath = LocalClasspath.of(Classloader[Tests.type])
        import highlighting.typecheckedScala

        Scala.highlight(source)

      val judged: List[Token] = featured(court).lines.to[List].flat

      test(m"the court has no errors"):
        featured(court).diagnostics.map(_.message)
      . assert(_.nil)

      test(m"a use of an erased parameter is erased"):
        each(judged, "proof")
      . assert(_ == List("parameter:erased", "parameter:erased", "parameter:erased"))

      test(m"a use of a tracked value is tracked"):
        each(judged, "seat")
      . assert(_ == List("val:tracked", "val:tracked"))

      test(m"a use of an update method is an update"):
        each(judged, "decree")
      . assert(_ == List("def:update", "def:update"))

      test(m"a use of a consume method is a consume"):
        each(judged, "dissolve")
      . assert(_ == List("def:consume", "def:consume"))

      test(m"a use of an into parameter is into"):
        each(judged, "heir")
      . assert(_ == List("parameter:into", "parameter:into"))

      test(m"a parameter which tracks a capability is a capability"):
        each(judged, "court")
      . assert(_ == List("parameter:capability", "parameter:capability", "parameter:capability", "parameter:capability"))

      test(m"the typer does not take away what the parse said"):
        val source = "def duel: Int =\n  val wound = 1\n  wound"
        (each(tokensOf(source), "wound"), each(typed(source), "wound"))
      . assert(_ == (List("val:local", ":"), List("val:local", "val:local")))

    // A caller which has the trees already, a compiler plugin or a language server, has them
    // highlighted without the source being compiled again.
    suite(m"A caller's own trees"):
      import dotty.tools.dotc, dotc.core.Contexts, dotc.util.SourceFile

      val verse = "class Feud:\n  lazy val dawn: Int = 1\n  def duel(blade: Int): Int = blade + dawn\n"

      def lines(code: SourceCode): List[Text] =
        code.lines.to[List].flat.map: token =>
          t"${token.text}:${token.accent.show}:${token.sort.lay("")(_.show)}:${shown(token)}"

      test(m"an untyped tree is highlighted as its source would be"):
        given Contexts.Context = Contexts.ContextBase().initialCtx.fresh
        val source = SourceFile.virtual("feud.scala", verse)
        val untyped = dotc.parsing.Parsers.Parser(source).parse()

        lines(SourceCode.tokenized(source, untyped))
      . assert(_ == lines(Scala.highlight(verse)))

      test(m"a typed tree is highlighted as its source would be when typechecked"):
        given (Compiler.Event is Loggable) = Loggable.silent[Compiler.Event]
        given Scalac.Loading = Scalac.Loading.Shared
        import strategies.throwUnsafely

        Scalac[3.8](Nil).on(LocalClasspath.of(Classloader[Tests.type])).session:
          val frontend = compilation.frontend
          val context = frontend.context.fresh
          context.setSetting(context.settings.YstopAfter, scala.List("typer"))
          val source = SourceFile.virtual("feud.scala", verse)
          val run = frontend.compiler.newRun(using context)
          run.compileSources(scala.List(source))
          val unit = run.units.head

          val own = lines(SourceCode.typechecked(source, unit.untpdTree, unit.tpdTree)(using run.runContext))

          given Scalac.Session.Frontend = frontend
          import highlighting.sessionScala

          (own, lines(Scala.highlight(verse)), own.filter(_.starts("dawn:")))
      . assert: (own, whole, dawn) =>
          own == whole && dawn == List("dawn:term:val:lazy", "dawn:term:val:lazy")

    test(m"typechecked highlighting reports diagnostics for ill-typed code"):
      given Scalac[3.8, Toolchain.Universe.Classfile] = Scalac[3.8](Nil)
      given LocalClasspath = LocalClasspath.of(Classloader[Tests.type])
      import highlighting.typecheckedScala

      Scala.highlight("val n: Int = \"oops\"").diagnostics.size
    .assert(_ > 0)

    test(m"no completions are computed without a caret"):
      given Scalac[3.8, Toolchain.Universe.Classfile] = Scalac[3.8](Nil)
      given LocalClasspath = LocalClasspath.of(Classloader[Tests.type])
      import highlighting.typecheckedScala

      Scala.highlight(snippet).completions
    .assert(_ == Unset)

    test(m"a bare type position completes in-scope types"):
      given Scalac[3.8, Toolchain.Universe.Classfile] = Scalac[3.8](Nil)
      given LocalClasspath = LocalClasspath.of(Classloader[Tests.type])
      import highlighting.typecheckedScala

      val source = "val x: Li"
      Scala.highlight(source, caret = source.length.z).completions.lay(Nil)(_.items.map(_.name))
    .assert(_.has("List"))

    test(m"a type application completes in-scope types"):
      given Scalac[3.8, Toolchain.Universe.Classfile] = Scalac[3.8](Nil)
      given LocalClasspath = LocalClasspath.of(Classloader[Tests.type])
      import highlighting.typecheckedScala

      val source = "val x = collection.mutable.Map[Li"
      Scala.highlight(source, caret = source.length.z).completions.lay(Nil)(_.items.map(_.name))
    .assert(_.has("List"))

    test(m"a bare term position completes in-scope names"):
      given Scalac[3.8, Toolchain.Universe.Classfile] = Scalac[3.8](Nil)
      given LocalClasspath = LocalClasspath.of(Classloader[Tests.type])
      import highlighting.typecheckedScala

      val source = "val x = Li"
      Scala.highlight(source, caret = source.length.z).completions.lay(Nil)(_.items.map(_.name))
    .assert(_.has("List"))

    test(m"completions at a member selection include the type's methods"):
      given Scalac[3.8, Toolchain.Universe.Classfile] = Scalac[3.8](Nil)
      given LocalClasspath = LocalClasspath.of(Classloader[Tests.type])
      import highlighting.typecheckedScala

      val source = "val xs = List(1, 2, 3)\nval y = xs.m"
      Scala.highlight(source, caret = source.length.z).completions.lay(Nil)(_.items.map(_.name))
    .assert(_.has("map"))

    test(m"a member completion carries its owner-qualified name"):
      given Scalac[3.8, Toolchain.Universe.Classfile] = Scalac[3.8](Nil)
      given LocalClasspath = LocalClasspath.of(Classloader[Tests.type])
      import highlighting.typecheckedScala

      val source = "val xs = List(1, 2, 3)\nval y = xs.lengthCompa"

      Scala.highlight(source, caret = source.length.z).completions.lay(Nil): completions =>
        completions.items.filter(_.name == "lengthCompare").map(_.qualified)
    .assert(_.has("scala.collection.immutable.List#lengthCompare"))

    test(m"an object member's qualified name uses a dot"):
      given Scalac[3.8, Toolchain.Universe.Classfile] = Scalac[3.8](Nil)
      given LocalClasspath = LocalClasspath.of(Classloader[Tests.type])
      import highlighting.typecheckedScala

      val source = "val y = List.emp"

      Scala.highlight(source, caret = source.length.z).completions.lay(Nil): completions =>
        completions.items.filter(_.name == "empty").map(_.qualified)
    .assert(_.has("scala.collection.immutable.List.empty"))

    test(m"an inherited member is qualified by the class which declares it"):
      given Scalac[3.8, Toolchain.Universe.Classfile] = Scalac[3.8](Nil)
      given LocalClasspath = LocalClasspath.of(Classloader[Tests.type])
      import highlighting.typecheckedScala

      val source = "val xs = List(1, 2, 3)\nval y = xs.isEmp"

      Scala.highlight(source, caret = source.length.z).completions.lay(Nil): completions =>
        completions.items.filter(_.name == "isEmpty").map(_.qualified)
    .assert(_.all(_.let(_.ends("#isEmpty")).or(false)))

    test(m"a top-level definition is qualified by its package"):
      given Scalac[3.8, Toolchain.Universe.Classfile] = Scalac[3.8](Nil)
      given LocalClasspath = LocalClasspath.of(Classloader[Tests.type])
      import highlighting.typecheckedScala

      val source = "val y = harlequin.topLev"

      Scala.highlight(source, caret = source.length.z).completions.lay(Nil): completions =>
        completions.items.filter(_.name == "topLevelProbe").map(_.qualified)
    .assert(_.has("harlequin.topLevelProbe"))

    test(m"a keyword has no qualified name"):
      given Scalac[3.8, Toolchain.Universe.Classfile] = Scalac[3.8](Nil)
      given LocalClasspath = LocalClasspath.of(Classloader[Tests.type])
      import highlighting.typecheckedScala

      val source = "val y = List(1).map(x => x); va"

      Scala.highlight(source, caret = source.length.z).completions.lay(Nil): completions =>
        completions.items.filter(_.kind == prophesy.Completion.Kind.Keyword).map(_.qualified)
    .assert(_.all(_.absent))

    test(m"a Dynamic receiver completes through its Completable companion"):
      given Scalac[3.8, Toolchain.Universe.Classfile] = Scalac[3.8](Nil)
      given LocalClasspath = LocalClasspath.of(Classloader[Tests.type])
      import highlighting.typecheckedScala

      val source =
        "val creature: harlequin.Creature = new harlequin.Creature {}\nval x = creature.ha"

      Scala.highlight(source, caret = source.length.z).completions.lay(Nil)(_.items.map(_.name))
    .assert(_.has("habitat"))

    test(m"dynamic completions are filtered by the partial member name"):
      given Scalac[3.8, Toolchain.Universe.Classfile] = Scalac[3.8](Nil)
      given LocalClasspath = LocalClasspath.of(Classloader[Tests.type])
      import highlighting.typecheckedScala

      val source =
        "val creature: harlequin.Creature = new harlequin.Creature {}\nval x = creature.ha"

      Scala.highlight(source, caret = source.length.z).completions.lay(Nil)(_.items.map(_.name))
    .assert(!_.has("diet"))

    // Elaborations record what the typer added at a call site — inferred type arguments and
    // synthesized `using` arguments — on the callee's token, and never anything written.
    suite(m"Elaborations"):
      def elaborationsOf(source: Text, word: Text): List[prophesy.Elaboration] =
        given Scalac[3.8, Toolchain.Universe.Classfile] = Scalac[3.8](Nil)
        given LocalClasspath = LocalClasspath.of(Classloader[Tests.type])
        import highlighting.typecheckedScala

        Scala.highlight(source).lines.to[List].flat
        . filter(_.text == word)
        . map(_.meta.let(_.elaboration)).sift[prophesy.Elaboration]

      val snippet =
        "def pick[element](x: element)(using Ordering[element]): element = x\nval chosen = pick(9)"

      test(m"an inferred type argument is recorded on the callee token"):
        elaborationsOf(snippet, "pick").bind(_.typeArguments).map(_.qualified)
      . assert(_.exists(_.subsumes("Int")))

      test(m"a synthesized using argument names the resolved given"):
        elaborationsOf(snippet, "pick").bind(_.givenArguments).map(_.name)
      . assert(_.exists(_.subsumes("Ordering")))

      test(m"explicit arguments are never recorded"):
        val explicit =
          "def pick[element](x: element)(using Ordering[element]): element = x\n"
          + "val chosen = pick[Int](9)(using Ordering.Int)"

        elaborationsOf(explicit, "pick")
      . assert(_.nil)

    // Fragment analysis is pure text+lexer work — no compiler givens — so a completion host
    // can split its input before deciding whether to invoke the typechecker at all.
    suite(m"Fragment analysis"):
      test(m"a bare identifier has no member base"):
        Fragment.memberBase("leng", 4)
      . assert(_ == (Unset, "leng"))

      test(m"a member selection splits at the dot"):
        Fragment.memberBase("text.le", 7)
      . assert(_ == ("text.", "le"))

      test(m"a chained call keeps the whole receiver"):
        Fragment.memberBase("hal.nym(sly).qu", 15)
      . assert(_ == ("hal.nym(sly).", "qu"))

      test(m"the partial ends at the cursor, not the end of input"):
        Fragment.memberBase("text.length", 7)
      . assert(_ == ("text.", "le"))

      test(m"a value followed by space is an infix receiver"):
        Fragment.infixBase("xs ma", 5)
      . assert(_ == ("xs.", "ma"))

      test(m"a bracketed receiver is scanned as a balanced group"):
        Fragment.infixBase("hal(nym, sly) ma", 16)
      . assert(_ == ("hal(nym, sly).", "ma"))

      test(m"a keyword before the space is not a receiver"):
        Fragment.infixBase("if co", 5)
      . assert(_ == (Unset, "co"))

      test(m"a soft keyword before the space is not a receiver"):
        Fragment.infixBase("inline de", 9)
      . assert(_ == (Unset, "de"))

      test(m"a binding name after val is not a receiver"):
        Fragment.infixBase("val xs ma", 9)
      . assert(_ == (Unset, "ma"))

      test(m"an operator before the space is not a receiver"):
        Fragment.infixBase("x + le", 6)
      . assert(_ == (Unset, "le"))

      test(m"an expression start scans back over selections and brackets"):
        Fragment.expressionStart("hal(nym).sly")
      . assert(_ == 0)

      test(m"an expression start stops at an operator"):
        Fragment.expressionStart("a + hal.nym")
      . assert(_ == 4)

      test(m"a soft modifier before the space is not a receiver"):
        Fragment.infixBase("erased ab", 9)
      . assert(_ == (Unset, "ab"))

      test(m"the identifier character test is shared"):
        List('a', '_', '9', '-', ' ').map(Fragment.identifierChar(_))
      . assert(_ == List(true, true, true, false, false))

    // The bracket-depth scanners are text-only: no lexer, no compiler.
    suite(m"Bracket-depth scanning"):
      test(m"unclosed brackets are listed innermost first"):
        Fragment.unclosed("hal(nym, List[Int")
      . assert(_ == List(']', ')'))

      test(m"a closed group leaves nothing unclosed"):
        Fragment.unclosed("hal(nym)")
      . assert(_ == Nil)

      test(m"a bracket inside a string literal does not count"):
        Fragment.unclosed("hal(\"(\", ")
      . assert(_ == List(')'))

      test(m"an escaped quote does not end a string literal"):
        Fragment.unclosed("hal(\"\\\"(\", ")
      . assert(_ == List(')'))

      test(m"a bracket inside a triple-quoted string does not count"):
        Fragment.unclosed("hal(\"\"\"a \" (\"\"\")")
      . assert(_ == Nil)

      test(m"a bracket inside a line comment does not count"):
        Fragment.unclosed("hal( // (\nnym")
      . assert(_ == List(')'))

      test(m"a bracket inside a block comment does not count"):
        Fragment.unclosed("hal( /* ( /* [ */ */ nym")
      . assert(_ == List(')'))

      test(m"a bracket character literal does not count"):
        Fragment.unclosed("hal('(', '\\'')")
      . assert(_ == Nil)

      test(m"a quoted expression's brace counts"):
        Fragment.unclosed("'{ hal")
      . assert(_ == List('}'))

      test(m"a stray closer is ignored"):
        Fragment.unclosed("hal) + nym(")
      . assert(_ == List(')'))

      test(m"the return-type colon is at depth zero"):
        Fragment.outermost("def f(a: Int)[T <: (X: Y)]: String", ':')
      . assert(_ == 26)

      test(m"a parameter colon is not at depth zero"):
        Fragment.outermost("def f(a: Int)", ':')
      . assert(_ == Unset)

      test(m"a predicate sees the offset of each depth-zero character"):
        val line = "def f(a: Int = 1) => Int = a"
        Fragment.outermost(line): offset =>
          Primitive.charAt(line, offset) == '=' && Primitive.charAt(line, offset + 1) != '>'
      . assert(_ == 25)

      test(m"a split keeps commas inside groups"):
        Fragment.split("a.*, b.{c, d}, e.given", ',').map(_.trim)
      . assert(_ == List("a.*", "b.{c, d}", "e.given"))

      test(m"a split without a separator is the whole input"):
        Fragment.split("a.b", ',')
      . assert(_ == List("a.b"))

      test(m"a split keeps empty parts"):
        Fragment.split("a,,b,", ',')
      . assert(_ == List("a", "", "b", ""))

      test(m"groups are the parameter clauses of a header"):
        Fragment.groups("def f[T](a: T, b: (Int, Int))(using c: C): T")
      . assert(_ == List("a: T, b: (Int, Int)", "using c: C"))

      test(m"square groups are the type parameter clauses"):
        Fragment.groups("def f[T <: (A | B)](a: T)", '[')
      . assert(_ == List("T <: (A | B)"))

      test(m"an unfinished group is omitted"):
        Fragment.groups("def f(a: Int)(b: ")
      . assert(_ == List("a: Int"))

    // Keyword completions come from prophesy's curated pattern tree over the reversed lexeme
    // context at the caret; tokenized depth suffices, so no compiler givens are needed.
    suite(m"Keyword completions"):
      def keywordsAt(source: Text): List[Text] =
        Scala.highlight(source, caret = source.length.z).completions
        . lay(Nil)(_.items.map(_.name))

      test(m"a partial identifier at the start of input completes to keywords"):
        keywordsAt("va")
      . assert(_ == List("val", "var"))

      test(m"imp completes to import, and implicit is never offered"):
        keywordsAt("imp")
      . assert(_ == List("import"))

      test(m"transparent offers inline and trait"):
        keywordsAt("transparent ")
      . assert { words => words.has("inline") && words.has("trait") }

      test(m"transparent inline unambiguously offers definitions"):
        keywordsAt("transparent inline ")
      . assert(_ == List("def", "given"))

      test(m"a definition's parameter list offers using"):
        keywordsAt("def f(")
      . assert(_.has("using"))

      test(m"a call's argument list offers expressions, not definitions"):
        val words = keywordsAt("hal(")
        (words.has("new"), words.has("val"))
      . assert(_ == (true, false))

      test(m"a member selection offers no statement keywords"):
        keywordsAt("hal.")
      . assert(!_.has("val"))

      test(m"a fresh binding position suppresses all completions"):
        Scala.highlight("val ", caret = "val ".size.z).completions.let(_.items.size)
      . assert(_ == 0)

      test(m"a new statement line offers statement keywords"):
        keywordsAt("val x = 1\nva")
      . assert(_ == List("val", "var"))

      test(m"an indented continuation after = is an expression position"):
        keywordsAt("val x =\n  ")
      . assert(_.has("new"))

      test(m"a value on the same line offers match"):
        keywordsAt("xs ")
      . assert(_.has("match"))

      test(m"an if condition is followed by then"):
        keywordsAt("if x ")
      . assert(_.has("then"))

      test(m"match is followed by case"):
        keywordsAt("xs match ")
      . assert(_ == List("case"))

      test(m"a context bound offers no keywords"):
        keywordsAt("def fn[T: ")
      . assert(_ == Nil)

      test(m"a parameter type ascription offers no keywords"):
        keywordsAt("def f(x: ")
      . assert(_ == Nil)

      test(m"a val type ascription offers no keywords"):
        keywordsAt("val x: ")
      . assert(_ == Nil)

      test(m"an indented template body after a colon offers definitions"):
        keywordsAt("class Play:\n  va")
      . assert(_ == List("val", "var"))

      test(m"an operator continues an expression"):
        keywordsAt("val x = 1 + ")
      . assert { words => words.has("new") && !words.has("val") }
