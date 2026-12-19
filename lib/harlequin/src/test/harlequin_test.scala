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

    proscenium.List(t"habitat", t"diet").map: name =>
      prophesy.Completion(name, prophesy.Completion.Kind.Term, Syntax(TypeRepr.of[Text]))

trait Creature extends Dynamic:
  def selectDynamic(name: String): Text = t""

object Tests extends Suite("highlighting", m"Harlequin Tests"):
  def run(): Unit =
    val snippet = t"val xs = List(1, 2, 3)"

    def typeOf(tokens: List[Token], text: Text): Optional[Text] =
      tokens.seek(_.text == text).let: token =>
        token.meta.let(_.tpe.qualified)

    // A missing `Inspectable` is never a compile error — `derived` always succeeds and
    // substitutes a marked `toString`, `Showable` or `Encodable` rendering — so coverage can
    // only be held in place by asserting on the renderings themselves.
    suite(m"Native-rendering coverage"):
      test(m"harlequin's types inspect natively"):
        Inspectable.fallbacks
         ( Token(t"val", Accent.Keyword).inspect,
           Token(t"xs", Accent.Term, role = Token.Role.Binding).inspect )
      . assert(_ == Nil)

      test(m"a token inspects with all of its state"):
        Token(t"val", Accent.Keyword).inspect
      . assert(_ == Text("Token(text:t\"val\" ╱ accent:Keyword ╱ meta:○ ╱ span:⟪∅⟫ ╱ role:○)"))

    test(m"tokenized highlighting attaches no type metadata"):
      Scala.highlight(snippet).lines.to[List].flat.map(_.meta).sift[Token.Meta]
    .assert(_ == Nil)

    test(m"tokenized highlighting survives expressions nested deeper than ten"):
      Scala.highlight(t"val sum: Int = 1 + 2 + 3 + 4 + 5 + 6 + 7 + 8 + 9 + 10 + 11 + 12")
      . lines.to[List].flat.count(_.text == t"+")
    .assert(_ == 11)

    test(m"each token carries its line and column position"):
      val tokens = Scala.highlight(t"val n =\n  List").lines.to[List].flat

      tokens.map: token =>
        (token.text, token.span.startLine.lay(-1)(_.n0), token.span.startColumn.lay(-1)(_.n0))
    .assert(_.has((t"List", 1, 2)))

    // The binding/usage tagging runs on the parser output alone, so it is
    // exercised by the tokenized (no-typer) path. `tagOf` reads the accent and role (as
    // their rendered names) of the first token whose text matches.
    def tagOf(source: Text, word: Text)(using Highlight): (Text, Text) =
      Scala.highlight(source).lines.to[List].flat.seek(_.text == word).lay((t"", t"")): token =>
        (token.accent.show, token.role.lay(t"")(_.show))

    test(m"a val name is a term binding"):
      tagOf(t"val alpha = 1", t"alpha")
    .assert(_ == (t"term", t"binding"))

    test(m"a term usage is a term reference"):
      tagOf(t"val beta = gamma", t"gamma")
    .assert(_ == (t"term", t"usage"))

    test(m"a type usage is a typal usage"):
      tagOf(t"val n: List = xs", t"List")
    .assert(_ == (t"typal", t"usage"))

    test(m"a tuple-pattern val binds each name as a term"):
      val source = t"val (aa, bb) = pair"
      (tagOf(source, t"aa"), tagOf(source, t"bb"))
    .assert(_ == ((t"term", t"binding"), (t"term", t"binding")))

    test(m"a case-clause pattern binder is a term binding"):
      tagOf(t"val qq = nums.map { case xx => xx }", t"xx")
    .assert(_ == (t"term", t"binding"))

    test(m"a for-comprehension binder is a term binding"):
      val source = t"val qq = for cc <- items yield cc"
      (tagOf(source, t"cc"), tagOf(source, t"items"))
    .assert(_ == ((t"term", t"binding"), (t"term", t"usage")))

    test(m"a defined type parameter is a typal binding"):
      tagOf(t"def gg[TT](vv: TT) = vv", t"TT")
    .assert(_ == (t"typal", t"binding"))

    test(m"a value parameter is a term binding"):
      tagOf(t"def gg[TT](vv: TT) = vv", t"vv")
    .assert(_ == (t"term", t"binding"))

    // Soft keywords are identifiers to the scanner: the parse tree says which are keywords.
    suite(m"Soft keywords"):
      test(m"extension before a parameter is a keyword"):
        tagOf(t"extension (left: Text) def twice: Text = left+left", t"extension")
      . assert(_ == (t"keyword", t""))

      test(m"extension before a type parameter is a keyword"):
        tagOf(t"extension [value](list: List[value]) def second: value = list(1)", t"extension")
      . assert(_ == (t"keyword", t""))

      test(m"consume before a parameter is a modifier, and binds nothing"):
        val source = t"def drain(consume buffer: Buffer^): Unit = ()"
        (tagOf(source, t"consume"), tagOf(source, t"buffer"))
      . assert(_ == ((t"modifier", t""), (t"term", t"binding")))

      test(m"update before a method is a modifier"):
        tagOf(t"class Cell extends Mutable { update def set(value: Int): Unit = () }", t"update")
      . assert(_ == (t"modifier", t""))

      test(m"an erased parameter's modifier is a modifier"):
        tagOf(t"def prove(erased proof: Proof): Unit = ()", t"erased")
      . assert(_ == (t"modifier", t""))

      test(m"an inline parameter's modifier is a modifier"):
        tagOf(t"inline def scale(inline factor: Int): Int = factor", t"inline")
      . assert(_ == (t"modifier", t""))

      test(m"inline before a matched identifier is a modifier"):
        tagOf(t"inline def kind(act: Int): Int = inline act match { case _ => 1 }", t"act")
      . assert(_ == (t"term", t"binding"))

      test(m"derives is a keyword"):
        tagOf(t"case class Point(x: Int, y: Int) derives Discernible", t"derives")
      . assert(_ == (t"keyword", t""))

      test(m"as in an import is a keyword"):
        tagOf(t"import scala.collection.mutable as scm", t"as")
      . assert(_ == (t"keyword", t""))

      test(m"as in an import selector is a keyword"):
        tagOf(t"import scala.collection.{mutable as scm}", t"as")
      . assert(_ == (t"keyword", t""))

      test(m"as naming a context bound is a keyword"):
        tagOf(t"def least[value: Ordering as ordering](left: value): value = left", t"as")
      . assert(_ == (t"keyword", t""))

      test(m"using in a parameter clause is a modifier"):
        tagOf(t"def run(using Monitor): Unit = ()", t"using")
      . assert(_ == (t"modifier", t""))

      test(m"using in an argument clause is a modifier"):
        tagOf(t"val result = run(using monitor)", t"using")
      . assert(_ == (t"modifier", t""))

      test(m"end of an end marker is a keyword"):
        tagOf(t"def run(using Monitor): Unit =\n  ()\nend run", t"end")
      . assert(_ == (t"keyword", t""))

      test(m"a value called extension is a term"):
        tagOf(t"val extension = 1", t"extension")
      . assert(_ == (t"term", t"binding"))

      test(m"an argument called as is a term"):
        tagOf(t"val scenes = list.map(as)", t"as")
      . assert(_ == (t"term", t"usage"))

      test(m"an operand called end is a term"):
        tagOf(t"val last = end + 1", t"end")
      . assert(_ == (t"term", t"usage"))

      test(m"a value called consume is a term"):
        tagOf(t"val consume = 1", t"consume")
      . assert(_ == (t"term", t"binding"))

      test(m"consume is a parameter's name where no feature makes it a modifier"):
        given Highlight = new Highlight:
          def depth: Highlight.Depth = Highlight.Depth.Tokenized
          def compilation: Optional[Highlight.Compilation] = Unset
          override def features: List[Text] = Nil

        tagOf(t"def drain(consume: Buffer): Unit = ()", t"consume")
      . assert(_ == (t"term", t"binding"))

    suite(m"Captures"):
      test(m"each name in a capture set is a capture, and its type is not"):
        val source = t"val scene: Scene^{lights, curtain} = stage.scene"

        ( tagOf(source, t"lights"), tagOf(source, t"curtain"), tagOf(source, t"Scene"),
          tagOf(source, t"stage") )
      . assert: tags =>
          tags == ((t"term", t"capture"), (t"term", t"capture"), (t"typal", t"usage"),
              (t"term", t"usage"))

      test(m"a selected capture's last name is a capture"):
        tagOf(t"val scene: Scene^{stage.lights} = stage.scene", t"lights")
      . assert(_ == (t"term", t"capture"))

      test(m"a capture before a function's result is a capture"):
        tagOf(t"val cue: Actor -> {prompter} Line = speak", t"prompter")
      . assert(_ == (t"term", t"capture"))

      test(m"a name in a capture set of one is a capture"):
        tagOf(t"val scene: Scene^{lights} = stage.scene", t"lights")
      . assert(_ == (t"term", t"capture"))

      test(m"a read-only capture is a capture"):
        tagOf(t"val scene: Scene^{lights.rd, curtain} = stage.scene", t"lights")
      . assert(_ == (t"term", t"capture"))

      test(m"an empty capture set still highlights"):
        tagOf(t"val scene: Scene^{} = stage.scene", t"Scene")
      . assert(_ == (t"typal", t"usage"))

      test(m"a name after the capture set is a usage again"):
        tagOf(t"val scene: Scene^{lights} = curtain", t"curtain")
      . assert(_ == (t"term", t"usage"))

      test(m"braces without capture checking hold no captures"):
        given Highlight = new Highlight:
          def depth: Highlight.Depth = Highlight.Depth.Tokenized
          def compilation: Optional[Highlight.Compilation] = Unset
          override def features: List[Text] = Nil

        tagOf(t"val scene = stage.map { lights => lights }", t"lights")
      . assert(_ == (t"term", t"binding"))

    test(m"typechecked highlighting resolves the type of a val"):
      given Scalac[3.8, Toolchain.Universe.Classfile] = Scalac[3.8](Nil)
      given LocalClasspath = LocalClasspath.of(Classloader[Tests.type])
      import highlighting.typecheckedScala

      typeOf(Scala.highlight(snippet).lines.to[List].flat.to[List], t"xs").or(t"")
    .assert { rendered => rendered.subsumes(t"List") && rendered.subsumes(t"Int") }

    // Within a warm compiler session, a snippet is typed against what the session has compiled:
    // `Earlier` is on no classpath, only in the session's symbol table.
    test(m"session highlighting types a snippet against the session's compiles"):
      given (Compiler.Event is Loggable) = Loggable.silent[Compiler.Event]
      // A front end is the compiler's own values, so the session's compiler is the suite's.
      given Scalac.Loading = Scalac.Loading.Shared
      import strategies.throwUnsafely

      Scalac[3.8](Nil).on(LocalClasspath.of(Classloader[Tests.type])).session:
        compilation.compile(Map(t"earlier.scala" -> t"object Earlier:\n  val number: Int = 1\n"))
        given Scalac.Session.Frontend = compilation.frontend
        import highlighting.sessionScala

        val first = Scala.highlight(t"val later = Earlier.number")
        val second = Scala.highlight(t"val again = List(Earlier.number)")

        ( first.diagnostics.size,
          typeOf(first.lines.to[List].flat.to[List], t"later").or(t""),
          typeOf(second.lines.to[List].flat.to[List], t"again").or(t"") )
    .assert: (errors, later, again) =>
      errors == 0 && later.subsumes(t"Int") && again.subsumes(t"List") && again.subsumes(t"Int")

    test(m"typechecked highlighting reports diagnostics for ill-typed code"):
      given Scalac[3.8, Toolchain.Universe.Classfile] = Scalac[3.8](Nil)
      given LocalClasspath = LocalClasspath.of(Classloader[Tests.type])
      import highlighting.typecheckedScala

      Scala.highlight(t"val n: Int = \"oops\"").diagnostics.size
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

      val source = t"val x: Li"
      Scala.highlight(source, caret = source.length.z).completions.lay(Nil)(_.items.map(_.name))
    .assert(_.has(t"List"))

    test(m"a type application completes in-scope types"):
      given Scalac[3.8, Toolchain.Universe.Classfile] = Scalac[3.8](Nil)
      given LocalClasspath = LocalClasspath.of(Classloader[Tests.type])
      import highlighting.typecheckedScala

      val source = t"val x = collection.mutable.Map[Li"
      Scala.highlight(source, caret = source.length.z).completions.lay(Nil)(_.items.map(_.name))
    .assert(_.has(t"List"))

    test(m"a bare term position completes in-scope names"):
      given Scalac[3.8, Toolchain.Universe.Classfile] = Scalac[3.8](Nil)
      given LocalClasspath = LocalClasspath.of(Classloader[Tests.type])
      import highlighting.typecheckedScala

      val source = t"val x = Li"
      Scala.highlight(source, caret = source.length.z).completions.lay(Nil)(_.items.map(_.name))
    .assert(_.has(t"List"))

    test(m"completions at a member selection include the type's methods"):
      given Scalac[3.8, Toolchain.Universe.Classfile] = Scalac[3.8](Nil)
      given LocalClasspath = LocalClasspath.of(Classloader[Tests.type])
      import highlighting.typecheckedScala

      val source = t"val xs = List(1, 2, 3)\nval y = xs.m"
      Scala.highlight(source, caret = source.length.z).completions.lay(Nil)(_.items.map(_.name))
    .assert(_.has(t"map"))

    test(m"a member completion carries its owner-qualified name"):
      given Scalac[3.8, Toolchain.Universe.Classfile] = Scalac[3.8](Nil)
      given LocalClasspath = LocalClasspath.of(Classloader[Tests.type])
      import highlighting.typecheckedScala

      val source = t"val xs = List(1, 2, 3)\nval y = xs.lengthCompa"

      Scala.highlight(source, caret = source.length.z).completions.lay(Nil): completions =>
        completions.items.filter(_.name == t"lengthCompare").map(_.qualified)
    .assert(_.has(t"scala.collection.immutable.List#lengthCompare"))

    test(m"an object member's qualified name uses a dot"):
      given Scalac[3.8, Toolchain.Universe.Classfile] = Scalac[3.8](Nil)
      given LocalClasspath = LocalClasspath.of(Classloader[Tests.type])
      import highlighting.typecheckedScala

      val source = t"val y = List.emp"

      Scala.highlight(source, caret = source.length.z).completions.lay(Nil): completions =>
        completions.items.filter(_.name == t"empty").map(_.qualified)
    .assert(_.has(t"scala.collection.immutable.List.empty"))

    test(m"an inherited member is qualified by the class which declares it"):
      given Scalac[3.8, Toolchain.Universe.Classfile] = Scalac[3.8](Nil)
      given LocalClasspath = LocalClasspath.of(Classloader[Tests.type])
      import highlighting.typecheckedScala

      val source = t"val xs = List(1, 2, 3)\nval y = xs.isEmp"

      Scala.highlight(source, caret = source.length.z).completions.lay(Nil): completions =>
        completions.items.filter(_.name == t"isEmpty").map(_.qualified)
    .assert(_.all(_.let(_.ends(t"#isEmpty")).or(false)))

    test(m"a top-level definition is qualified by its package"):
      given Scalac[3.8, Toolchain.Universe.Classfile] = Scalac[3.8](Nil)
      given LocalClasspath = LocalClasspath.of(Classloader[Tests.type])
      import highlighting.typecheckedScala

      val source = t"val y = harlequin.topLev"

      Scala.highlight(source, caret = source.length.z).completions.lay(Nil): completions =>
        completions.items.filter(_.name == t"topLevelProbe").map(_.qualified)
    .assert(_.has(t"harlequin.topLevelProbe"))

    test(m"a keyword has no qualified name"):
      given Scalac[3.8, Toolchain.Universe.Classfile] = Scalac[3.8](Nil)
      given LocalClasspath = LocalClasspath.of(Classloader[Tests.type])
      import highlighting.typecheckedScala

      val source = t"val y = List(1).map(x => x); va"

      Scala.highlight(source, caret = source.length.z).completions.lay(Nil): completions =>
        completions.items.filter(_.kind == prophesy.Completion.Kind.Keyword).map(_.qualified)
    .assert(_.all(_.absent))

    test(m"a Dynamic receiver completes through its Completable companion"):
      given Scalac[3.8, Toolchain.Universe.Classfile] = Scalac[3.8](Nil)
      given LocalClasspath = LocalClasspath.of(Classloader[Tests.type])
      import highlighting.typecheckedScala

      val source =
        t"val creature: harlequin.Creature = new harlequin.Creature {}\nval x = creature.ha"

      Scala.highlight(source, caret = source.length.z).completions.lay(Nil)(_.items.map(_.name))
    .assert(_.has(t"habitat"))

    test(m"dynamic completions are filtered by the partial member name"):
      given Scalac[3.8, Toolchain.Universe.Classfile] = Scalac[3.8](Nil)
      given LocalClasspath = LocalClasspath.of(Classloader[Tests.type])
      import highlighting.typecheckedScala

      val source =
        t"val creature: harlequin.Creature = new harlequin.Creature {}\nval x = creature.ha"

      Scala.highlight(source, caret = source.length.z).completions.lay(Nil)(_.items.map(_.name))
    .assert(!_.has(t"diet"))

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
        t"def pick[element](x: element)(using Ordering[element]): element = x\nval chosen = pick(9)"

      test(m"an inferred type argument is recorded on the callee token"):
        elaborationsOf(snippet, t"pick").bind(_.typeArguments).map(_.qualified)
      . assert(_.exists(_.subsumes(t"Int")))

      test(m"a synthesized using argument names the resolved given"):
        elaborationsOf(snippet, t"pick").bind(_.givenArguments).map(_.name)
      . assert(_.exists(_.subsumes(t"Ordering")))

      test(m"explicit arguments are never recorded"):
        val explicit =
          t"def pick[element](x: element)(using Ordering[element]): element = x\n"
          + t"val chosen = pick[Int](9)(using Ordering.Int)"

        elaborationsOf(explicit, t"pick")
      . assert(_.nil)

    // Fragment analysis is pure text+lexer work — no compiler givens — so a completion host
    // can split its input before deciding whether to invoke the typechecker at all.
    suite(m"Fragment analysis"):
      test(m"a bare identifier has no member base"):
        Fragment.memberBase(t"leng", 4)
      . assert(_ == (Unset, t"leng"))

      test(m"a member selection splits at the dot"):
        Fragment.memberBase(t"text.le", 7)
      . assert(_ == (t"text.", t"le"))

      test(m"a chained call keeps the whole receiver"):
        Fragment.memberBase(t"hal.nym(sly).qu", 15)
      . assert(_ == (t"hal.nym(sly).", t"qu"))

      test(m"the partial ends at the cursor, not the end of input"):
        Fragment.memberBase(t"text.length", 7)
      . assert(_ == (t"text.", t"le"))

      test(m"a value followed by space is an infix receiver"):
        Fragment.infixBase(t"xs ma", 5)
      . assert(_ == (t"xs.", t"ma"))

      test(m"a bracketed receiver is scanned as a balanced group"):
        Fragment.infixBase(t"hal(nym, sly) ma", 16)
      . assert(_ == (t"hal(nym, sly).", t"ma"))

      test(m"a keyword before the space is not a receiver"):
        Fragment.infixBase(t"if co", 5)
      . assert(_ == (Unset, t"co"))

      test(m"a soft keyword before the space is not a receiver"):
        Fragment.infixBase(t"inline de", 9)
      . assert(_ == (Unset, t"de"))

      test(m"a binding name after val is not a receiver"):
        Fragment.infixBase(t"val xs ma", 9)
      . assert(_ == (Unset, t"ma"))

      test(m"an operator before the space is not a receiver"):
        Fragment.infixBase(t"x + le", 6)
      . assert(_ == (Unset, t"le"))

      test(m"an expression start scans back over selections and brackets"):
        Fragment.expressionStart(t"hal(nym).sly")
      . assert(_ == 0)

      test(m"an expression start stops at an operator"):
        Fragment.expressionStart(t"a + hal.nym")
      . assert(_ == 4)

      test(m"a soft modifier before the space is not a receiver"):
        Fragment.infixBase(t"erased ab", 9)
      . assert(_ == (Unset, t"ab"))

      test(m"the identifier character test is shared"):
        List('a', '_', '9', '-', ' ').map(Fragment.identifierChar(_))
      . assert(_ == List(true, true, true, false, false))

    // The bracket-depth scanners are text-only: no lexer, no compiler.
    suite(m"Bracket-depth scanning"):
      test(m"unclosed brackets are listed innermost first"):
        Fragment.unclosed(t"hal(nym, List[Int")
      . assert(_ == List(']', ')'))

      test(m"a closed group leaves nothing unclosed"):
        Fragment.unclosed(t"hal(nym)")
      . assert(_ == Nil)

      test(m"a bracket inside a string literal does not count"):
        Fragment.unclosed(t"hal(\"(\", ")
      . assert(_ == List(')'))

      test(m"an escaped quote does not end a string literal"):
        Fragment.unclosed(t"hal(\"\\\"(\", ")
      . assert(_ == List(')'))

      test(m"a bracket inside a triple-quoted string does not count"):
        Fragment.unclosed(t"hal(\"\"\"a \" (\"\"\")")
      . assert(_ == Nil)

      test(m"a bracket inside a line comment does not count"):
        Fragment.unclosed(t"hal( // (\nnym")
      . assert(_ == List(')'))

      test(m"a bracket inside a block comment does not count"):
        Fragment.unclosed(t"hal( /* ( /* [ */ */ nym")
      . assert(_ == List(')'))

      test(m"a bracket character literal does not count"):
        Fragment.unclosed(t"hal('(', '\\'')")
      . assert(_ == Nil)

      test(m"a quoted expression's brace counts"):
        Fragment.unclosed(t"'{ hal")
      . assert(_ == List('}'))

      test(m"a stray closer is ignored"):
        Fragment.unclosed(t"hal) + nym(")
      . assert(_ == List(')'))

      test(m"the return-type colon is at depth zero"):
        Fragment.outermost(t"def f(a: Int)[T <: (X: Y)]: String", ':')
      . assert(_ == 26)

      test(m"a parameter colon is not at depth zero"):
        Fragment.outermost(t"def f(a: Int)", ':')
      . assert(_ == Unset)

      test(m"a predicate sees the offset of each depth-zero character"):
        val line = t"def f(a: Int = 1) => Int = a"
        Fragment.outermost(line): offset =>
          line.s.charAt(offset) == '=' && line.s.charAt(offset + 1) != '>'
      . assert(_ == 25)

      test(m"a split keeps commas inside groups"):
        Fragment.split(t"a.*, b.{c, d}, e.given", ',').map(_.trim)
      . assert(_ == List(t"a.*", t"b.{c, d}", t"e.given"))

      test(m"a split without a separator is the whole input"):
        Fragment.split(t"a.b", ',')
      . assert(_ == List(t"a.b"))

      test(m"a split keeps empty parts"):
        Fragment.split(t"a,,b,", ',')
      . assert(_ == List(t"a", t"", t"b", t""))

      test(m"groups are the parameter clauses of a header"):
        Fragment.groups(t"def f[T](a: T, b: (Int, Int))(using c: C): T")
      . assert(_ == List(t"a: T, b: (Int, Int)", t"using c: C"))

      test(m"square groups are the type parameter clauses"):
        Fragment.groups(t"def f[T <: (A | B)](a: T)", '[')
      . assert(_ == List(t"T <: (A | B)"))

      test(m"an unfinished group is omitted"):
        Fragment.groups(t"def f(a: Int)(b: ")
      . assert(_ == List(t"a: Int"))

    // Keyword completions come from prophesy's curated pattern tree over the reversed lexeme
    // context at the caret; tokenized depth suffices, so no compiler givens are needed.
    suite(m"Keyword completions"):
      def keywordsAt(source: Text): List[Text] =
        Scala.highlight(source, caret = source.length.z).completions
        . lay(Nil)(_.items.map(_.name))

      test(m"a partial identifier at the start of input completes to keywords"):
        keywordsAt(t"va")
      . assert(_ == List(t"val", t"var"))

      test(m"imp completes to import, and implicit is never offered"):
        keywordsAt(t"imp")
      . assert(_ == List(t"import"))

      test(m"transparent offers inline and trait"):
        keywordsAt(t"transparent ")
      . assert { words => words.has(t"inline") && words.has(t"trait") }

      test(m"transparent inline unambiguously offers definitions"):
        keywordsAt(t"transparent inline ")
      . assert(_ == List(t"def", t"given"))

      test(m"a definition's parameter list offers using"):
        keywordsAt(t"def f(")
      . assert(_.has(t"using"))

      test(m"a call's argument list offers expressions, not definitions"):
        val words = keywordsAt(t"hal(")
        (words.has(t"new"), words.has(t"val"))
      . assert(_ == (true, false))

      test(m"a member selection offers no statement keywords"):
        keywordsAt(t"hal.")
      . assert(!_.has(t"val"))

      test(m"a fresh binding position suppresses all completions"):
        Scala.highlight(t"val ", caret = t"val ".size.z).completions.let(_.items.size)
      . assert(_ == 0)

      test(m"a new statement line offers statement keywords"):
        keywordsAt(t"val x = 1\nva")
      . assert(_ == List(t"val", t"var"))

      test(m"an indented continuation after = is an expression position"):
        keywordsAt(t"val x =\n  ")
      . assert(_.has(t"new"))

      test(m"a value on the same line offers match"):
        keywordsAt(t"xs ")
      . assert(_.has(t"match"))

      test(m"an if condition is followed by then"):
        keywordsAt(t"if x ")
      . assert(_.has(t"then"))

      test(m"match is followed by case"):
        keywordsAt(t"xs match ")
      . assert(_ == List(t"case"))

      test(m"a context bound offers no keywords"):
        keywordsAt(t"def fn[T: ")
      . assert(_ == Nil)

      test(m"a parameter type ascription offers no keywords"):
        keywordsAt(t"def f(x: ")
      . assert(_ == Nil)

      test(m"a val type ascription offers no keywords"):
        keywordsAt(t"val x: ")
      . assert(_ == Nil)

      test(m"an indented template body after a colon offers definitions"):
        keywordsAt(t"class Play:\n  va")
      . assert(_ == List(t"val", t"var"))

      test(m"an operator continues an expression"):
        keywordsAt(t"val x = 1 + ")
      . assert { words => words.has(t"new") && !words.has(t"val") }
