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
package prophesy

import anticipation.*
import rudiments.*
import symbolism.*
import vacuous.*
import KeywordPattern.{Element, Expectation}
import Lexeme.Bracket

// The curated pattern tree for Scala keyword completion: hand-written source, derived from —
// and checked against — the corpus analysis produced by the `keywords` tool (`make
// keywords`), which reports the observed keyword set and settling depth of every reversed
// caret context across the Soundness and proscala corpora (~445,000 keyword occurrences).
//
// Curation notes. Corpus sets are pruned of soft-modifier noise: a word like `update` or
// `open` after `def` is a method *name*, not a keyword, so definition heads carry a binding
// expectation instead. Grammar knowledge the corpus under-attests is added back: `class` and
// `object` after `case` (the scanner fuses fully-typed `case class` into one token, so the
// pair never appears in corpus contexts), and expression keywords at the start of input,
// where a REPL line may begin with an expression though a source file rarely does.
// Deliberate exclusions, as in Flame: `implicit` (superseded by `given`/`using`) and
// Scala-2-style `with` after `:` are never offered. Where a context merges two grammatical
// positions the lexeme stream cannot separate — an indented template body after `:` and a
// same-line type ascription, say — the union is offered: a keyword offered where it is not
// strictly valid is harmless, whereas a missing one is a failure.
@unexported
object ScalaKeywords:
  // The alphanumeric hard keywords of Scala 3: reserved everywhere, so never an identifier.
  val hard: Set[Text] =
    Set("abstract", "case", "catch", "class", "def", "do", "else", "enum", "export",
        "extends", "false", "final", "finally", "for", "given", "if", "implicit",
        "import", "lazy", "macro", "match", "new", "null", "object", "override",
        "package", "private", "protected", "return", "sealed", "super", "then", "this",
        "throw", "trait", "true", "try", "type", "val", "var", "while", "with",
        "yield")

  // The alphanumeric soft keywords: identifiers the parser reads as keywords in particular
  // positions (`inline def`, `extension (x: T)`, `import a.b as c`, …), which a lexer without
  // that lookahead tags as plain identifiers. A completion host that must decide whether a
  // word is a name — a binding to mint, an infix receiver — needs them alongside the hard set.
  val soft: Set[Text] =
    Set("as", "derives", "end", "erased", "extension", "infix", "inline", "opaque",
        "open", "throws", "tracked", "transparent", "using")

  // Every Scala 3 keyword, hard and soft. The one copy shared by harlequin's `Fragment` and
  // any host that rejects a keyword as a fresh name.
  val all: Set[Text] = hard + soft

  private val expression: Set[Text] =
    Set("new", "if", "for", "while", "try", "throw", "return", "super", "this",
        "true", "false", "null")

  private val modifiers: Set[Text] =
    Set("final", "sealed", "abstract", "private", "protected", "override", "lazy",
        "inline", "transparent", "opaque", "open", "infix")

  private val definition: Set[Text] =
    Set("val", "var", "def", "given", "type", "class", "object", "trait", "enum",
        "case", "case class", "case object", "extension", "import", "export",
        "package") +
      modifiers

  private val statement: Set[Text] = definition + expression

  // Keywords continuing a completed expression or definition on the same line.
  private val continuation: Set[Text] =
    Set("match", "with", "then", "else", "do", "yield", "if", "catch", "finally",
        "extends")

  // Modifiers valid at the head of a parameter (a `(` whose preceding tokens name a
  // definition), including `case class` member visibility.
  private val parameter: Keywords =
    Keywords
      ( Set("using", "erased", "inline", "tracked", "val", "var", "private",
            "protected", "final", "override"),
        Expectation.TermBinding )

  private def leaf(keywords: Set[Text]): KeywordPattern = KeywordPattern(Keywords(keywords))

  private def leaf(keywords: Set[Text], expectation: Expectation): KeywordPattern =
    KeywordPattern(Keywords(keywords, expectation))

  private def word(text: Text): Element = Element.Exact(Lexeme.Keyword(text))
  private def glyph(text: Text): Element = Element.Exact(Lexeme.Symbol(text))

  // A definition head introducing a parameter list: `def f(`, `given (`, `extension (`,
  // `class C(` and friends. Reversed order: the `(`'s branch on `Term` then the keyword.
  private val parameterHeads: List[(Element, KeywordPattern)] =
    List("def", "given", "extension", "class", "trait", "enum", "case class")
    . map: keyword => word(keyword) -> KeywordPattern(parameter)

  val pattern: KeywordPattern =
    KeywordPattern
      ( Unset,
        List
         ( // Statement boundaries: everything that can begin a statement, plus the
           // continuations that may lawfully start a fresh line (`else`, `catch`, `end`…).
           Element.Exact(Lexeme.Break) -> leaf(statement + continuation + Set("end", "case")),

           Element.Exact(Lexeme.Start) -> leaf(statement),
           glyph(";") -> leaf(statement),
           Element.Exact(Lexeme.Open(Bracket.Brace)) -> leaf(statement + Set("case")),

           // A definition or lambda right-hand side; an indented block after `=`/`=>` also
           // reaches here, since a more deeply indented line is not a `Break`.
           glyph("=") -> leaf(statement),
           glyph("=>") -> leaf(statement + Set("case")),
           glyph("?=>") -> leaf(statement),
           glyph("<-") -> leaf(expression),

           // A member selection: keywords are impossible apart from postfix `match`,
           // singleton `.type` and import/export `.given`; member completions remain valid.
           glyph(".") -> leaf(Set("match", "type", "given"), Expectation.Nothing),

           // After `:`, a pure type position is recognized where the preceding tokens make
           // it unambiguous — a context bound (`[T: `), a parameter or member ascription
           // (`(x: `, `val x: `, `def x: `) — and offers no keywords at all; elsewhere the
           // union with an indented template body's definition keywords is offered, since
           // the lexeme stream cannot separate `class Play:` from an ascription.
           glyph(":") ->
             KeywordPattern
               ( Keywords(definition, Expectation.TypeIdentifier),
                 List
                  ( Element.Exact(Lexeme.Typal) ->
                    KeywordPattern
                      ( Unset,
                        List
                         ( Element.Exact(Lexeme.Open(Bracket.Square)) ->
                           leaf(Set(), Expectation.TypeIdentifier),
                           glyph(",") -> leaf(Set(), Expectation.TypeIdentifier) ) ),
                    Element.Exact(Lexeme.Term) ->
                      KeywordPattern
                        ( Unset,
                          List
                           ( Element.Exact(Lexeme.Open(Bracket.Round)) ->
                             leaf(Set(), Expectation.TypeIdentifier),
                             glyph(",") -> leaf(Set(), Expectation.TypeIdentifier),
                             word("val") -> leaf(Set(), Expectation.TypeIdentifier),
                             word("var") -> leaf(Set(), Expectation.TypeIdentifier),
                             word("def") -> leaf(Set(), Expectation.TypeIdentifier) ) ) ) ),
           glyph("@") -> leaf(Set("inline"), Expectation.TypeIdentifier),
           glyph("<:") -> leaf(Set(), Expectation.TypeIdentifier),
           glyph(">:") -> leaf(Set(), Expectation.TypeIdentifier),

           // In an argument list, an expression (or a `(using …)` given argument) may
           // begin; in a parameter list — recognized one lexeme deeper by the definition
           // keyword before the name, or by the `]`/`)` of an earlier clause — a parameter
           // modifier or fresh binding is expected instead.
           Element.Exact(Lexeme.Open(Bracket.Round)) ->
             KeywordPattern
               ( Keywords(expression + Set("using", "erased", "inline")),
                 List
                  ( Element.Exact(Lexeme.Term) ->
                    KeywordPattern(Keywords(expression + Set("using")), parameterHeads),
                    // A class/trait name lexes as a *type* identifier, so `class Play(` finds
                    // its parameter position through a `Typal` branch.
                    Element.Exact(Lexeme.Typal) ->
                      KeywordPattern(Keywords(expression), parameterHeads),
                    Element.Exact(Lexeme.Close(Bracket.Square)) -> KeywordPattern(parameter),
                    Element.Exact(Lexeme.Close(Bracket.Round)) -> KeywordPattern(parameter) ) ),

           Element.Exact(Lexeme.Open(Bracket.Square)) -> leaf(Set(), Expectation.TypeIdentifier),

           glyph(",") ->
             leaf
               ( expression +
                 Set("using", "erased", "inline", "val", "var", "final", "private",
                     "protected", "override", "given") ),

           // A completed expression, type or bracketed group: same-line continuations, plus
           // the definition keywords an indented body (after `extension (…)`, `package x`)
           // admits — the indented line is not a `Break`, so they surface here.
           Element.Exact(Lexeme.Term) ->
             KeywordPattern
               ( Keywords(continuation),
                 List
                  ( word("package") -> leaf(statement),
                    // An annotation: `@attribute` is followed by the annotated definition.
                    glyph("@") -> leaf(statement) ) ),

           Element.Exact(Lexeme.Typal) ->
             KeywordPattern
               ( Keywords(continuation + Set("val", "def", "type", "case", "class",
                   "private", "protected")),
                 // An annotation name lexes as a type: `@tailrec` is followed by the
                 // annotated definition, exactly as in the `Term` branch.
                 List(glyph("@") -> leaf(statement)) ),

           Element.Exact(Lexeme.Literal) -> leaf(continuation),
           Element.Exact(Lexeme.Close(Bracket.Round)) -> leaf(continuation + definition),
           Element.Exact(Lexeme.Close(Bracket.Square)) -> leaf(continuation + definition),
           Element.Exact(Lexeme.Close(Bracket.Brace)) -> leaf(continuation + definition),

           // Modifier follow-sets, from the corpus with identifier noise pruned.
           word("private") ->
             leaf(Set("val", "var", "def", "given", "type", "class", "object",
                 "trait", "enum", "case class", "case object", "final", "sealed",
                 "abstract", "lazy", "inline", "transparent", "opaque")),

           word("protected") ->
             leaf(Set("val", "var", "def", "given", "type", "class", "object",
                 "trait", "final", "abstract", "lazy", "inline", "override")),

           word("final") ->
             leaf(Set("val", "var", "def", "given", "type", "class", "object",
                 "case class", "abstract", "lazy", "inline", "override", "private",
                 "protected")),

           word("override") ->
             leaf(Set("val", "var", "def", "given", "type", "lazy", "inline",
                 "transparent", "opaque", "final", "private", "protected",
                 "abstract")),

           word("sealed") -> leaf(Set("trait", "class", "abstract", "case class")),
           word("abstract") -> leaf(Set("class", "trait", "override")),
           word("lazy") -> leaf(Set("val")),
           word("open") -> leaf(Set("class")),
           word("opaque") -> leaf(Set("type", "infix")),
           word("infix") -> leaf(Set("def", "type", "class", "trait", "enum", "abstract")),

           // After bare `inline`, a definition or an inline conditional may follow; after
           // `transparent inline`, only a definition can.
           word("inline") ->
             KeywordPattern
               ( Keywords(Set("def", "given", "val", "if", "match", "infix")),
                 List(word("transparent") -> leaf(Set("def", "given"))) ),
           word("transparent") -> leaf(Set("inline", "trait", "def", "class")),
           word("implicit") -> leaf(Set("val", "def", "class", "object", "lazy", "final")),

           word("using") -> leaf(Set("erased", "inline", "val", "var")),
           word("erased") -> leaf(Set("given", "val", "inline")),
           word("tracked") -> leaf(Set("val")),
           word("update") -> leaf(Set("def", "inline", "private", "protected")),

           // Definition heads: a fresh name is expected, so member completions are
           // suppressed and no keywords offered.
           word("def") -> leaf(Set(), Expectation.TermBinding),
           word("val") -> leaf(Set(), Expectation.TermBinding),
           word("var") -> leaf(Set(), Expectation.TermBinding),
           word("object") -> leaf(Set(), Expectation.TermBinding),
           word("type") -> leaf(Set(), Expectation.TypeBinding),
           word("class") -> leaf(Set(), Expectation.TypeBinding),
           word("trait") -> leaf(Set(), Expectation.TypeBinding),
           word("enum") -> leaf(Set(), Expectation.TypeBinding),
           word("given") -> leaf(Set()),
           word("package") -> leaf(Set("object")),

           // Selections and references.
           word("import") -> leaf(Set()),
           word("export") -> leaf(Set()),
           word("new") -> leaf(Set(), Expectation.TypeIdentifier),
           word("extends") -> leaf(Set(), Expectation.TypeIdentifier),

           // Expression positions after control keywords.
           word("if") -> leaf(expression),
           word("else") -> leaf(statement),
           word("then") -> leaf(statement),
           word("do") -> leaf(statement),
           word("try") -> leaf(statement),
           word("finally") -> leaf(expression),
           word("yield") -> leaf(expression),
           word("return") -> leaf(expression),
           word("throw") -> leaf(expression),
           word("while") -> leaf(expression),

           word("match") -> leaf(Set("case")),
           word("catch") -> leaf(Set("case")),
           word("for") -> leaf(Set("case", "given")),
           word("case") -> leaf(Set("class", "object", "given")),
           word("with") -> leaf(Set("def", "val", "type", "override", "given")),
           word("end") -> leaf(Set("if", "match", "for", "while", "try", "given",
               "extension")),

           // The open class of operators the exact branches above do not enumerate: an
           // expression continues after `+`, `::`, `++` and their kin.
           Element.AnySymbol -> leaf(expression) ) )
