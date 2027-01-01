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

import java.util as ju
import java.util.concurrent.atomic as juca

import scala.annotation

import dotty.tools.dotc.*, core.*, parsing.*, util.*
import dotty.tools.dotc.core.NameOps.{isVarPattern, stripModuleClassSuffix}
import dotty.tools.dotc.reporting.Diagnostic as CompilerDiagnostic
import dotty.tools.dotc.reporting.HideNonSensicalMessages
import dotty.tools.dotc.reporting.Reporter
import dotty.tools.dotc.reporting.UniqueMessagePositions

import anticipation.*
import denominative.*
import proscenium.dysasymptotics.{linearSize, unboundedSize}
import gossamer.*
import rudiments.*
import gossamer.collationComparable, gossamer.collations.codepointCollation
import rudiments.sortingAlgorithms.timsort
import stenography.*
import symbolism.*
import vacuous.*
import murmuration.to

object SourceCode:
  object Accent:
    given showable: Accent is spectacular.Showable = _.identifier.lower

  // An accent is a *colour category*, and nothing more: a palette maps each accent to one
  // colour. `Term` is a term and `Typal` is a type. Whether a term or type token is a
  // binding or a usage is an orthogonal annotation carried by the token (see `Token.Role`), not a
  // colour distinction — so a `val`'s name and a use of it share the same accent, and a
  // separate styling policy may add italic/bold to bindings.
  enum Accent derives Discernible:
    case Error, Number, String, Term, Typal, Keyword, Symbol, Parens, Modifier, Unparsed

  private def accent(token: Int): Accent =
    if token <= 2 then Accent.Error
    else if token == 3 || token == 10 || token == 11 then Accent.String
    else if token >= 4 && token <= 9 || token == 23 || token == 24 || token == 42 || token == 43
    then Accent.Number
    else if token == 14 then Accent.Term
    else if token >= 20 && token <= 62 && Tokens.modifierTokens.has(token) then Accent.Modifier
    else if token >= 20 && token <= 66 then Accent.Keyword
    else if token >= 78 && token <= 99 then Accent.Symbol
    else Accent.Parens

  // The soft modifiers: the compiler's `Tokens.softModifierNames`, and the four it reads as
  // modifiers only under a language feature (`Scanners.isSoftModifier`). The scanner returns
  // each as an identifier. The parse tree says which of them are modifiers (see `Trees`); the
  // lookahead of `soften` is what is left for source which does not parse.
  private val modifiers: List[Text] =
    List
      ( "inline", "into", "opaque", "open", "transparent", "infix", "update", "consume",
        "erased", "tracked" )

  private val soft: Set[Text] = modifiers.to[Set]

  // The quality which a modifier's own word names, where it names one: so that a renderer may
  // colour `erased` apart from `private`. `using` is how `given` is spelt on a parameter.
  private val wordQualities: Map[Text, Token.Quality] =
    Map
      ( "lazy"        -> Token.Quality.Lazy,
        "inline"      -> Token.Quality.Inline,
        "transparent" -> Token.Quality.Transparent,
        "open"        -> Token.Quality.Open,
        "infix"       -> Token.Quality.Infix,
        "into"        -> Token.Quality.Into,
        "given"       -> Token.Quality.Given,
        "using"       -> Token.Quality.Given,
        "abstract"    -> Token.Quality.Abstract,
        "erased"      -> Token.Quality.Erased,
        "tracked"     -> Token.Quality.Tracked,
        "consume"     -> Token.Quality.Consume,
        "update"      -> Token.Quality.Update )

  private def worded(word: Text): List[Token.Quality] = wordQualities.at(word).lay(Nil)(List(_))

  // The qualities a declaration's flags say were written on it, for an untyped tree's modifiers
  // and for a symbol alike. What a flag is also given to without its having been written — an
  // object is lazy, a trait is abstract — is left out where the flags are read.
  private val flagQualities: List[(Flags.Flag, Token.Quality)] =
    List
      ( (Flags.Inline, Token.Quality.Inline),
        (Flags.Transparent, Token.Quality.Transparent),
        (Flags.Open, Token.Quality.Open),
        (Flags.Infix, Token.Quality.Infix),
        (Flags.Into, Token.Quality.Into),
        (Flags.Given, Token.Quality.Given),
        (Flags.Erased, Token.Quality.Erased),
        (Flags.Tracked, Token.Quality.Tracked) )

  // Whether typing may say `specific` of a name which the parse said was `general`: a sort is
  // refined, and never contradicted.
  private def particular(general: Token.Sort, specific: Token.Sort): Boolean =
    import Token.Sort.*

    general match
      case Val    => specific == Parameter || specific == Given || specific == EnumCase
      case Def    => specific == Given || specific == Extension
      case Type   => specific == OpaqueType || specific == TypeParameter
      case Object => specific == Given || specific == EnumCase
      case Class  => specific == Enum || specific == EnumCase
      case _      => false

  // `using` is no modifier, but is read as a keyword wherever it is spelt: the list which
  // `Lexis` classifies an identifier by.
  private[harlequin] val softOrUsing: Set[Text] = ("using" :: modifiers).to[Set]

  // Every word the scanner returns as an identifier and the parser may read as a keyword or a
  // modifier: the tokens `Trees` looks among.
  private val words: Set[Text] =
    ("using" :: "extension" :: "derives" :: "as" :: "throws" :: modifiers).to[Set]

  // The identifier tokens of `source` which are spelt as one of `words`, by where they start.
  private def softWords(source: SourceFile, found: ju.TreeMap[Int, Text])(using Contexts.Context)
  :   Unit =

    val scanner = Scanners.Scanner(source)

    def recur(): Unit = scanner.token match
      case Tokens.EOF => ()

      case token =>
        if token == Tokens.IDENTIFIER then
          val word: Text = Universal.toString(scanner.name)
          if words.has(word) then found.put(scanner.offset, word)

        scanner.nextToken()
        recur()

    recur()

  // Where the Scala library was loaded from, a jar or a directory, if the classloader says.
  private def scalaLibrary: Optional[Text] =
    Optional(Universal.getClass(scala.Predef).getProtectionDomain).let: domain =>
      Optional(domain.getCodeSource).let: source =>
        Optional(source.getLocation).let: location => java.io.File(location.toURI).getPath.nn

  // The language features the parser is told of: those of the compilation, if there is one,
  // since its options are known; otherwise those the `Highlight` names.
  private def features(highlighting: Highlight): List[Text] =
    highlighting.compilation.lay(highlighting.features): compilation =>
      compilation.arguments.flatMap: argument =>
        if argument.starts("-language:") then argument.skip(10).cut(",") else Nil

  def apply(language: ProgrammingLanguage, text: Text, caret: Optional[Ordinal])
    ( using highlighting: Highlight )
  :   SourceCode =

    // For the typechecked/compiled pipelines, run the compiler frontend (and, for
    // `Compiled`, the post-typer phases) to resolve types, collect diagnostics, and
    // — when a caret is given — compute completions. Types are always read from the
    // typer-stopped run, so they stay source-level.
    val resolved
    :   Optional[( Map[(Int, Int), Syntax],
                   Map[(Int, Int), prophesy.Elaboration],
                   List[Diagnostic],
                   Optional[Completions],
                   Map[(Int, Int), Refinement] )] =

      if highlighting.depth == Highlight.Depth.Tokenized then Unset else
        highlighting.compilation.let: compilation =>
          resolveTypes(text, compilation, highlighting.depth == Highlight.Depth.Compiled, caret)

    val metaMap: Map[(Int, Int), Syntax] = resolved.lay(Map())(_(0))
    val elaborations: Map[(Int, Int), prophesy.Elaboration] = resolved.lay(Map())(_(1))
    val diagnostics: List[Diagnostic] = resolved.lay(Nil)(_(2))
    val resolvedCompletions: Optional[Completions] = resolved.lay(Unset)(_(3))
    val refinements: Map[(Int, Int), Refinement] = resolved.lay(Map())(_(4))

    // Keyword completions come from the curated pattern tree over the reversed lexeme
    // context at the caret — no compiler run, so they are offered in every depth, including
    // `Tokenized` (where they are the only completions). In a binding position (a fresh name
    // is expected) the resolved member completions are deliberately dropped.
    val completions: Optional[Completions] =
      if language != Scala then resolvedCompletions else
        caret.lay(resolvedCompletions): caret =>
          val (prefix, context) = Lexis.context(text, caret)
          val found = prophesy.ScalaKeywords.pattern(context)

          val words = prefix.lay(found.keywords): p => found.keywords.filter(_.starts(p))

          val prefixLength = prefix.lay(0)(_.length)
          val replace = Span.offset(caret - prefixLength, prefixLength)

          val wordList: List[Text] = words.to[List]
          val sorted:   List[Text] = wordList.sort

          val items =
            sorted.map: word =>
              val syntax = Syntax.Symbolic(word)
              Completion(word, Completion.Kind.Keyword, syntax)

          val binding =
            found.expectation == prophesy.KeywordPattern.Expectation.TermBinding ||
              found.expectation == prophesy.KeywordPattern.Expectation.TypeBinding

          val typal =
            found.expectation == prophesy.KeywordPattern.Expectation.TypeIdentifier

          // In a pure type position, only type-shaped resolved items (and the packages and
          // modules that prefix them) are offered.
          val resolvedItems: List[Completion] =
            if typal then
              resolvedCompletions.lay(Nil): resolved =>
                resolved.items.filter: item =>
                  item.kind == Completion.Kind.Type || item.kind == Completion.Kind.Module ||
                    item.kind == Completion.Kind.Package
            else
              resolvedCompletions.lay(Nil)(_.items)

          val merged = items + resolvedItems

          if binding then Completions(replace, items)
          else if merged.nil then resolvedCompletions
          else Completions(replace, merged)

    val source: SourceFile = SourceFile.virtual("<highlighting>", text)
    val words: ju.TreeMap[Int, Text] = ju.TreeMap()

    // Parse `source` in a context of its own, which the scanner then shares. A context with
    // no classpath has no definitions, and suffices for everything but one thing: for a
    // capture set of two references or more, or of none, the parser asks the definitions for
    // a union or for `Nothing`, and fails. So the parse is tried three ways: bare; then, if
    // that failed, with definitions read from wherever the Scala library was loaded from;
    // and last without the language features, as every parse was once, where a capture set
    // is not read as one at all.
    def parse(features: List[Text], library: Optional[Text]): (Contexts.Context, Trees) =
      val context0 = Contexts.ContextBase().initialCtx.fresh.setReporter(Reporter.NoReporter)
      context0.setSetting(context0.settings.source, "future")

      // `consume` and `update` are modifiers only under capture checking, `erased` and
      // `tracked` under their own features: the parser must know them, or it reads `consume`
      // as the name of the parameter it modifies.
      val enabled = java.util.ArrayList[String]()

      features.each: feature =>
        enabled.add(feature)
        ()

      context0.setSetting
        ( context0.settings.language,
          Universal.cast[scala.List[config.Settings.Setting.ChoiceWithHelp[String]]]
            ( scala.jdk.CollectionConverters.ListHasAsScala(enabled).asScala.toList ) )

      library.lay(dotty.tools.dotc.HarlequinBase.prime(using context0)): library =>
        context0.setSetting(context0.settings.classpath, library)
        context0.initialize()(using context0)

      given context: Contexts.Context =
        context0.setCompilationUnit(CompilationUnit(source, false)(using context0))

      if language == Scala && words.isEmpty then softWords(source, words)
      val trees = Trees(words)
      trees.traverse(Parsers.Parser(source).compilationUnit())

      (context, trees)

    val parsed: (Contexts.Context, Trees) =
      try parse(features(highlighting), Unset) catch case scala.util.control.NonFatal(_) =>
        try scalaLibrary.lay(parse(Nil, Unset))(parse(features(highlighting), _))
        catch case scala.util.control.NonFatal(_) => parse(Nil, Unset)

    assemble
      ( language, text, source, parsed(1), metaMap, elaborations, refinements, diagnostics,
        completions )
      ( using parsed(0) )

  // Highlighting from trees the caller already has. A compiler service which keeps a document
  // open has parsed it already, and at intervals has typed it, in a compiler of the classes
  // Harlequin is linked against; nothing here parses or types it again. `untyped` is the parse
  // tree of `source`, and the context is the caller's own, which the one scan of the source
  // shares. The result is that of `Highlight.Depth.Tokenized`.
  def tokenized(source: SourceFile, untyped: ast.untpd.Tree)(using Contexts.Context): SourceCode =
    val text: Text = String(source.content)
    assemble(Scala, text, source, walk(source, untyped), Map(), Map(), Map(), Nil, Unset)

  // As `tokenized`, with what the typed tree of the same source says of each name: the result
  // is that of `Highlight.Depth.Typechecked`, and no compiler is run to make it. `typed` is the
  // tree the caller's typer made of `source`, and the context is the one it was typed in, or a
  // child of it: the symbols are read under it.
  def typechecked(source: SourceFile, untyped: ast.untpd.Tree, typed: ast.tpd.Tree)
    ( using context: Contexts.Context )
  :   SourceCode =

    val text: Text = String(source.content)
    val roots: List[ast.tpd.Tree] = List(typed)

    assemble
      ( Scala, text, source, walk(source, untyped), typesOf(roots), elaborationsOf(roots),
        refinementsOf(roots), Nil, Unset )

  // The walk of an untyped tree which both entry points above share with `apply`.
  private def walk(source: SourceFile, untyped: ast.untpd.Tree)(using Contexts.Context): Trees =
    val words: ju.TreeMap[Int, Text] = ju.TreeMap()
    softWords(source, words)
    val trees = Trees(words)
    trees.traverse(untyped)
    trees

  // The tokens of `source`, each with what the trees and the typer said of it, in lines.
  private def assemble
    ( language:     ProgrammingLanguage,
      text:         Text,
      source:       SourceFile,
      trees:        Trees,
      metaMap:      Map[(Int, Int), Syntax],
      elaborations: Map[(Int, Int), prophesy.Elaboration],
      refinements:  Map[(Int, Int), Refinement],
      diagnostics:  List[Diagnostic],
      completions:  Optional[Completions] )
    ( using context: Contexts.Context )
  :   SourceCode =

    val scanner =
      if language == Java then JavaScanners.JavaScanner(source) else Scanners.Scanner(source)

    def untab(text: Text): Chain[Token] =
      Chain(Token(text.sub("\t", "  "), Accent.Unparsed), Token.Newline)

    def hard(stream: Chain[Token]): Boolean = stream match
      case Token(_, Accent.Unparsed, _, _, _, _, _) #:: more                  => hard(more)
      case Token(text, Accent.Term, _, _, _, _, _) #:: more if soft.has(text) => hard(more)
      case Token(text, Accent.Keyword | Accent.Modifier, _, _, _, _, _) #:: _ => true
      case other                                                              => false

    // A word which is read as a modifier here, where the tree could not say so, names its
    // quality as one the tree found does.
    def modifier(text: Text): Token = Token(text, Accent.Modifier, qualities = worded(text).to[Set])

    def soften(stream: Chain[Token]): Chain[Token] = stream match
      case (Token(text@("using" | "erased"), Accent.Term, _, _, _, _, _)) #:: more =>
        modifier(text) #:: soften(more)

      case (token@Token(text, Accent.Term, _, _, _, _, _)) #:: more if soft.has(text) =>
        if hard(more) then modifier(text) #:: soften(more) else token #:: soften(more)

      case token #:: more =>
        token #:: soften(more)

      case _ =>
        Chain()

    // The `lead` calls below drop each line's trailing `Newline` token. They are gated on
    // `unboundedSize` because the receiver is a `Chain`, but each such chain holds a single
    // source line, so the traversal is bounded.
    def stream(lastEnd: Int = 0): Chain[Token] = scanner.token match
      case Tokens.EOF => untab(text.segment(lastEnd.z till text.limit)).filter(_.length > 0)

      case token =>
        val start = scanner.offset max lastEnd

        val unparsed: Chain[Token] =
          if lastEnd == start then Chain() else
            val lines: Chain[Text] = text.segment(lastEnd.z thru start.u).cut("\n").to[Chain]
            val tokens: Chain[Token] = lines.flatMap(untab(_).filter(_.length > 0))

            tokens.occupied.lay(tokens)(_.lead)

        scanner.nextToken()
        val end = scanner.lastOffset max start

        val meta: Optional[Token.Meta] =
          metaMap.at((start, end)).let: syntax => Token.Meta(syntax, elaborations.at((start, end)))

        val annotation: Optional[TokenTag] = trees(start, end)
        val tokenAccent: Accent = annotation.lay(accent(token))(_.accent)
        val role: Optional[Token.Role] = annotation.let(_.role)
        val named: Boolean = tokenAccent == Accent.Term || tokenAccent == Accent.Typal

        // What typing said of the name, if the source was typed: it may make the parse's sort
        // more particular, and may add to its qualities, and changes nothing else.
        val refinement: Optional[Refinement] =
          if named && !refinements.nil then refinements.at((start, end)) else Unset

        val sort: Optional[Token.Sort] =
          annotation.let(_.sort).lay(refinement.let(_.sort)): parsed =>
            refinement.let(_.sort).lay(parsed): typed =>
              if particular(parsed, typed) then typed else parsed

        // A modifier's own word, and `given`, which is a keyword of its own.
        val spelt: List[Token.Quality] =
          if start < end && (tokenAccent == Accent.Modifier || token == Tokens.GIVEN)
          then worded(text.segment(start.z thru end.u))
          else Nil

        val parsed: List[Token.Quality] = annotation.lay(Nil)(_.qualities)

        val found: List[Token.Quality] =
          if refinement.absent && spelt.nil then parsed
          else parsed + refinement.lay(Nil)(_.qualities) + spelt

        val qualities: Set[Token.Quality] = if found.nil then Token.Quality.none else found.to[Set]

        val content: Chain[Token] =
          if start == end then Chain() else
            val lines: Chain[Text] = text.segment(start.z thru end.u).cut("\n").to[Chain]

            val tokens: Chain[Token] = lines.flatMap: line =>
              Chain(Token(line, tokenAccent, meta, Span.empty, role, sort, qualities), Token.Newline)

            tokens.occupied.lay(tokens)(_.lead)

        unparsed #::: content #::: stream(end)


    // The tokens of each line, the last line first, in one pass: a line ends at each
    // `Token.Newline`, and what follows the last of them is a line if there is any of it.
    @annotation.tailrec
    def lines(rest: List[Token], line: List[Token] = Nil, done: List[List[Token]] = Nil)
    :   List[List[Token]] =

      rest match
        case Nil =>
          if line.nil then done else line.reverse :: done

        case head :: tail =>
          if head == Token.Newline then lines(tail, Nil, line.reverse :: done)
          else lines(tail, head :: line, done)

    def quoted(text: Text): Boolean =
      text.length > 0 &&
        { val first = Primitive.charAt(text, 0); first == '"' || first == '\'' || first == '`' }

    // Recovering from an unterminated quoted literal at the end of the input, the
    // Scala scanner spills the literal's final character into a separate token — so
    // `"ab` lexes as an error token `"a` followed by an identifier `b`. Fold each
    // such trailing run back into the error token, so an in-progress string (or char
    // or backquoted identifier) highlights as one consistent unit rather than having
    // its last character mis-coloured.
    @annotation.tailrec
    def coalesce(sequence: List[Token], done: List[Token] = Nil): List[Token] =
      sequence match
        case Nil => done.reverse

        case head :: tail if head.accent == Accent.Error && quoted(head.text) =>
          val (spill, rest) = tail.span(_.accent != Accent.Unparsed)

          if spill.nil then coalesce(tail, head :: done)
          else coalesce(rest, head.copy(text = t"${head.text}${spill.map(_.text).join}") :: done)

        case head :: tail =>
          coalesce(tail, head :: done)

    val tokens: List[Token] = coalesce(soften(stream()).to[List])

    // Give each token a `Line`-mode `Span` with its 0-based line and column,
    // accumulating token widths along each assembled line.
    val positioned = lines(tokens).reverse.indexed.map: (tokens, index) =>
      val columns: List[Int]           = tokens.trace(0)(_ + _.length)
      val paired:  List[(Token, Int)]  = tokens.zip(columns)

      paired.map: (token, column) =>
        val span = Span.line(index, column.z, token.length)
        token.copy(span = span)

    SourceCode
      ( language, 1, Array(positioned*), diagnostics = diagnostics,
        completions = completions )

  // The accent (colour category) and role (binding vs usage) resolved for a token span
  // from the parse tree; and, for a binding, what the name is and the modifiers it has.
  private case class TokenTag
    ( accent:    Accent,
      role:      Optional[Token.Role],
      sort:      Optional[Token.Sort] = Unset,
      qualities: List[Token.Quality]  = Nil )

  // What typing says of a name: the sort of the symbol it is, or refers to, and that symbol's
  // qualities.
  private case class Refinement(sort: Optional[Token.Sort], qualities: List[Token.Quality])

  // `words` are the identifier tokens which may be soft keywords (`softWords`). The scanner
  // cannot say which of them are: the parser decided each as it built the tree, so the tree is
  // where it is read from. A keyword's tag overrides any name's.
  private class Trees(words: ju.TreeMap[Int, Text]) extends ast.untpd.UntypedTreeTraverser:
    import ast.*, untpd.*

    private val trees: Registry.Shared[(Int, Int), TokenTag] = Registry.Shared()
    private val keywords: Registry.Shared[(Int, Int), TokenTag] = Registry.Shared()

    def apply(start: Int, end: Int): Optional[TokenTag] =
      keywords(_.at((start, end))).or(trees(_.at((start, end))))

    private def keyword(entry: ju.Map.Entry[Int, Text] | Null, word: Text, accent: Accent): Unit =
      Optional(entry).let: entry =>
        if entry.getValue.nn == word then
          val start = entry.getKey.nn
          keywords(_((start, start + word.length)) = TokenTag(accent, Unset))

    // The word `word`, if it is the token which starts at `offset`.
    private def at(word: Text, offset: Int, accent: Accent): Unit =
      keyword(words.floorEntry(offset), word, accent)
      . unless(Optional(words.floorKey(offset)).lay(true)(_ != offset))

    // The word `word`, if it is the last of the words before `offset`.
    private def before(word: Text, offset: Int, accent: Accent): Unit =
      keyword(words.lowerEntry(offset), word, accent)

    // The word `word`, if it is the first of the words from `start` and it begins before `end`.
    private def between(word: Text, start: Int, end: Int, accent: Accent): Unit =
      Optional(words.ceilingEntry(start)).let: entry =>
        if entry.getKey.nn < end then keyword(entry, word, accent)

    // A modifier's span is its token's. `consume` is no `Mod`: the parser records it as an
    // annotation whose span is the word's.
    private def modifiers(modifiers: Modifiers): Unit =
      def modifier(span: Spans.Span): Unit =
        if span.exists then
          Optional(words.get(span.start)).let: word =>
            if span.end - span.start == word.length then at(word, span.start, Accent.Modifier)

      modifiers.mods.foreach: mod => modifier(mod.span)

      modifiers.annotations.foreach: annotation => modifier(annotation.span)

    // Whether what is being walked stands within a block, where a definition is local; and
    // whether it is one of the methods of an extension. Each is the state of the walk, set on
    // the way into a tree and put back on the way out.
    private val local: juca.AtomicBoolean = juca.AtomicBoolean(false)
    private val extended: juca.AtomicBoolean = juca.AtomicBoolean(false)

    private def tag
      ( span:      Spans.Span,
        accent:    Accent,
        role:      Token.Role,
        sort:      Optional[Token.Sort] = Unset,
        qualities: List[Token.Quality]  = Nil )
    :   Unit =

      if span.exists then trees(_((span.start, span.end)) = TokenTag(accent, role, sort, qualities))

    // The modifiers written on a definition: those its flags record, and those which are
    // words of the source — `consume` is an annotation to the parser, and has no flag. `lazy`
    // and `abstract` are written only where the flags say, on an untyped tree, but for a given,
    // which the parser makes lazy. An `update` method is one which is mutable.
    private def written(mods: Modifiers, method: Boolean): List[Token.Quality] =
      // Most definitions have no modifier at all, and nothing is made for them.
      if mods.mods.isEmpty && mods.annotations.isEmpty && !qualified(mods) then Nil
      else modified(mods, method)

    // Whether a flag is set which says that a definition has a quality. They are asked one
    // by one, since flags of terms and flags of types do not go into one set.
    private def qualified(mods: Modifiers): Boolean =
      mods.is(Flags.Inline) || mods.is(Flags.Transparent) || mods.is(Flags.Open)
      || mods.is(Flags.Infix) || mods.is(Flags.Into) || mods.is(Flags.Given) || mods.is(Flags.Erased)
      || mods.is(Flags.Tracked) || mods.is(Flags.Lazy) || mods.is(Flags.Abstract)
      || mods.is(Flags.Mutable)

    private def modified(mods: Modifiers, method: Boolean): List[Token.Quality] =
      val flagged: List[Token.Quality] =
        flagQualities.filter { (flag, _) => mods.is(flag) }.map(_(1))

      val hard: List[Token.Quality] =
        (if mods.is(Flags.Lazy) && !mods.is(Flags.Given) then List(Token.Quality.Lazy) else Nil)
        + (if mods.is(Flags.Abstract) then List(Token.Quality.Abstract) else Nil)
        + (if method && mods.is(Flags.Mutable) then List(Token.Quality.Update) else Nil)

      val spans: scala.List[Spans.Span] = mods.mods.map(_.span) ++ mods.annotations.map(_.span)

      val spelt: List[Token.Quality] = List.from(spans).flatMap: span =>
        if !span.exists then Nil else
          Optional(words.get(span.start)).lay(Nil): word =>
            if span.end - span.start == word.length then worded(word) else Nil

      flagged + hard + spelt

    // A definition within a block is local, unless it is a parameter.
    private def placed(qualities: List[Token.Quality], parameter: Boolean): List[Token.Quality] =
      if local.get() && !parameter then Token.Quality.Local :: qualities else qualities

    private def typeSort(tree: TypeDef): Token.Sort = tree.rhs match
      case _: Template =>
        if tree.mods.is(Flags.Trait) then Token.Sort.Trait
        else if tree.mods.isEnumClass then Token.Sort.Enum
        else if tree.mods.isEnumCase then Token.Sort.EnumCase
        else Token.Sort.Class

      case _ =>
        if tree.mods.is(Flags.Opaque) then Token.Sort.OpaqueType else Token.Sort.Type

    private def moduleSort(mods: Modifiers): Token.Sort =
      if mods.isEnumCase then Token.Sort.EnumCase
      else if mods.is(Flags.Given) then Token.Sort.Given
      else Token.Sort.Object

    private def valueSort(mods: Modifiers): Token.Sort =
      if mods.is(Flags.Param) then Token.Sort.Parameter
      else if mods.is(Flags.Given) then Token.Sort.Given
      else if mods.isEnumCase then Token.Sort.EnumCase
      else if mods.is(Flags.Mutable) then Token.Sort.Var
      else Token.Sort.Val

    // Each name of a package clause: `verona` and `feud` of `package verona.feud`.
    private def packaged(tree: Tree)(using Contexts.Context): Unit = tree match
      case tree: Ident =>
        tag(tree.span, Accent.Term, Token.Role.Usage, Token.Sort.Package)

      case tree: Select =>
        tag(tree.nameSpan, Accent.Term, Token.Role.Usage, Token.Sort.Package)
        packaged(tree.qualifier)

      case _ =>
        ()

    // Walk what stands in a capture set, down to the references. The parser reads every one
    // as a term, a capture-set variable too: which it is is not known until the typer, so each
    // keeps the accent of a term. Of a selection (`stage.lights`) the last name is the
    // capture, and its qualifier an ordinary usage. The rest is the parser's own wrapping:
    // the retains annotation's constructor, applied to the union it joins the references
    // in, and the annotation of a `.rd` or `.only` reference.
    private def capture(tree: Tree)(using Contexts.Context): Unit = tree match
      case tree: Ident                => tag(tree.span, Accent.Term, Token.Role.Capture)
      case Apply(function, _)         => capture(function)
      case TypeApply(_, trees)        => trees.foreach(capture)
      case AppliedTypeTree(_, trees)  => trees.foreach(capture)
      case SingletonTypeTree(tree)    => capture(tree)
      case Annotated(tree, _)         => capture(tree)

      case tree: Select =>
        tag(tree.nameSpan, Accent.Term, Token.Role.Capture)
        traverse(tree.qualifier)

      case _ =>
        ()

    def ignored(tree: NameTree): Boolean =
      val name = tree.name.toTermName
      Universal.eq(name, StdNames.nme.ERROR) || Universal.eq(name, StdNames.nme.CONSTRUCTOR)

    // An `Ident` reached in pattern position that genuinely *binds* a name: a simple
    // lowercase-led var-pattern name, not the `_` wildcard, not a backquoted
    // stable-identifier usage (`` case `x` => ``), and not a type.
    private def isBinderIdent(tree: Ident): Boolean =
      !Universal.eq(tree.name, StdNames.nme.WILDCARD) && tree.name.isVarPattern &&
        !tree.isBackquoted && !tree.isType

    // Walk a subtree known to be in *pattern* position. Simple var-pattern binders and
    // `Bind` names are term bindings; everything else — extractor and stable-id usages,
    // literals, type ascriptions — routes back through the ordinary traversal so it keeps
    // its usage role.
    // `sort` and `qualities` are those of the names it binds: a value's, unless the pattern
    // is that of a `var`, or the names of an enumeration's cases.
    private def traversePattern
      ( tree: Tree, sort: Token.Sort = Token.Sort.Val, qualities: List[Token.Quality] = Nil )
      ( using Contexts.Context )
    :   Unit =

      tree match
        case tree: Ident if isBinderIdent(tree) || sort == Token.Sort.EnumCase =>
          tag(tree.span, Accent.Term, Token.Role.Binding, sort, placed(qualities, false))

        case tree: Bind =>
          tag(tree.nameSpan, Accent.Term, Token.Role.Binding, sort, placed(qualities, false))
          traversePattern(tree.body, sort, qualities)

        case Typed(expr, tpt) =>
          traversePattern(expr, sort, qualities)
          traverse(tpt)

        case Parens(pattern) =>
          traversePattern(pattern, sort, qualities)

        case Tuple(elements) =>
          elements.each(traversePattern(_, sort, qualities))

        case Alternative(alternatives) =>
          alternatives.each(traversePattern(_, sort, qualities))

        case Apply(function, arguments) =>
          traverse(function)
          arguments.each(traversePattern(_, sort, qualities))

        case TypeApply(function, arguments) =>
          traverse(function)
          arguments.each(traverse)

        case NamedArg(_, pattern) =>
          traversePattern(pattern, sort, qualities)

        case other =>
          traverse(other)

    // A pattern which is not that of a definition: one of a `case`, whose names are local
    // wherever it stands; or of a generator, whose names are parameters of the function the
    // generator becomes, and so are not.
    private def bound(pattern: Tree, enclosed: Boolean)(using Contexts.Context): Unit =
      val outer = local.get()
      local.set(enclosed)
      traversePattern(pattern)
      local.set(outer)

    private def softKeywords(tree: Tree)(using Contexts.Context): Unit = tree match
      case tree: MemberDef =>
        modifiers(tree.mods)

      case tree: ExtMethods =>
        if tree.span.exists then at("extension", tree.span.start, Accent.Keyword)

      case tree: Template =>
        tree.derived.headOption.foreach: derived =>
          if derived.span.exists then before("derives", derived.span.start, Accent.Keyword)

      case tree: ImportOrExport =>
        tree.selectors.foreach: selector =>
          if !selector.renamed.isEmpty && selector.imported.span.exists &&
            selector.renamed.span.exists
          then
            between("as", selector.imported.span.end, selector.renamed.span.start, Accent.Keyword)

      case tree: ContextBoundTypeTree =>
        if !tree.ownName.isEmpty && tree.tycon.span.exists && tree.span.exists
        then between("as", tree.tycon.span.end, tree.span.end, Accent.Keyword)

      case tree: Apply =>
        tree.applyKind match
          case ast.Trees.ApplyKind.Using =>
            tree.args.headOption.foreach: argument =>
              if tree.fun.span.exists && argument.span.exists
              then between("using", tree.fun.span.end, argument.span.start, Accent.Modifier)

          case _ =>
            ()

      case tree: If =>
        if tree.isInline && tree.span.exists then at("inline", tree.span.start, Accent.Modifier)

      case tree: Match =>
        if tree.isInline && tree.selector.span.exists
        then before("inline", tree.selector.span.start, Accent.Modifier)

      case InfixOp(_, operator: Ident, _) =>
        if operator.isType && operator.span.exists
        then at("throws", operator.span.start, Accent.Keyword)

      case _ =>
        ()

    def traverse(tree: Tree)(using Contexts.Context): Unit =
      softKeywords(tree)

      // The state as this tree found it, which is how it is left; a method knows from it
      // whether it is an extension's, and its own children are not.
      val outerLocal = local.get()
      val outerExtended = extended.get()
      extended.set(tree.isInstanceOf[ExtMethods])

      tree match
        case _: Block    => local.set(true)
        case _: Template => local.set(false)
        case _           => ()

      tree match
        // `T^{a, b}`: the references are the arguments of an annotation the parser marks.
        case Annotated(parent, annotation) if annotation.hasAttachment(RetainsAnnot) =>
          traverse(parent)
          capture(annotation)

        // `{a, b} T`, before a function type's result.
        case CapturesAndResult(references, parent) =>
          references.foreach(capture)
          traverse(parent)

        case tree: PackageDef =>
          packaged(tree.pid)
          tree.stats.foreach(traverse)

        case tree: NameTree if ignored(tree) => traverseChildren(tree)

        case tree: TypeDef if tree.mods.is(Flags.Param) =>
          tag
            ( tree.nameSpan, Accent.Typal, Token.Role.Binding, Token.Sort.TypeParameter,
              written(tree.mods, false) )

          traverseChildren(tree)

        case tree: ValDef =>
          val parameter = tree.mods.is(Flags.Param)

          // A parameter which takes a conversion says so in its type, `into[Heir]`, and not
          // with a modifier: the quality is the name's, and that of the word `into` there.
          val converted: Optional[Ident] = tree.tpt match
            case AppliedTypeTree(word: Ident, _)
              if parameter && Universal.toString(word.name) == "into" =>

              word

            case _ =>
              Unset

          val into: List[Token.Quality] = converted.lay(Nil) { _ => List(Token.Quality.Into) }

          tag
            ( tree.nameSpan, Accent.Term, Token.Role.Binding, valueSort(tree.mods),
              placed(written(tree.mods, false) + into, parameter) )

          traverseChildren(tree)
          converted.let { word => tag(word.span, Accent.Typal, Token.Role.Usage, Unset, into) }

        case tree: DefDef =>
          val sort =
            if tree.mods.is(Flags.Given) then Token.Sort.Given
            else if outerExtended then Token.Sort.Extension
            else Token.Sort.Def

          tag
            ( tree.nameSpan, Accent.Term, Token.Role.Binding, sort,
              placed(written(tree.mods, true), false) )

          traverseChildren(tree)

        case tree: ModuleDef =>
          tag
            ( tree.nameSpan, Accent.Typal, Token.Role.Binding, moduleSort(tree.mods),
              placed(written(tree.mods, false), false) )

          traverseChildren(tree)

        case tree: TypeDef =>
          tag
            ( tree.nameSpan, Accent.Typal, Token.Role.Binding, typeSort(tree),
              placed(written(tree.mods, false), false) )

          traverseChildren(tree)

        case tree: MemberDef =>
          tag(tree.nameSpan, Accent.Typal, Token.Role.Binding)
          traverseChildren(tree)

        case tree: Ident if tree.isType =>
          tag(tree.span, Accent.Typal, Token.Role.Usage)
          traverseChildren(tree)

        case tree: Ident =>
          tag(tree.span, Accent.Term, Token.Role.Usage)
          traverseChildren(tree)

        case tree: TypTree =>
          tag(tree.span, Accent.Typal, Token.Role.Usage)
          traverseChildren(tree)

        case CaseDef(pattern, guard, body) =>
          bound(pattern, true)
          traverse(guard)
          traverse(body)

        case GenFrom(pattern, expr, _) =>
          bound(pattern, false)
          traverse(expr)

        case GenAlias(pattern, expr) =>
          bound(pattern, false)
          traverse(expr)

        // The names of a `val` which is a pattern, and of the cases an enumeration lists
        // together, which the parser also holds as one.
        case tree: PatDef =>
          val sort =
            if tree.mods.isEnumCase then Token.Sort.EnumCase
            else if tree.mods.is(Flags.Mutable) then Token.Sort.Var
            else Token.Sort.Val

          val qualities = written(tree.mods, false)
          tree.pats.each(traversePattern(_, sort, qualities))
          traverse(tree.tpt)
          traverse(tree.rhs)

        case other =>
          traverseChildren(tree)

      local.set(outerLocal)
      extended.set(outerExtended)

  // Render a classpath to the `-classpath` argument string without needing an
  // ambient `System` capability (we only have directory and jar entries here).
  private def resolveTypes
    ( text:        Text,
      compilation: Highlight.Compilation,
      full:        Boolean,
      caret:       Optional[Ordinal] )
  :   ( Map[(Int, Int), Syntax],
        Map[(Int, Int), prophesy.Elaboration],
        List[Diagnostic],
        Optional[Completions],
        Map[(Int, Int), Refinement] ) =

    // Types always come from a typer-stopped run, so they are source-level even
    // in `Compiled` mode (later phases such as erasure would rewrite them).
    val (typerRun, _, typerDiagnostics) =
      frontend(text, compilation): context =>
        context.setSetting(context.settings.YstopAfter, scala.collection.immutable.List("typer"))

    val metaMap = collectTypes(typerRun)
    val elaborations = collectElaborations(typerRun)
    val refinements = collectRefinements(typerRun)

    val completions = caret.let: caret =>
      // The interactive driver is the primary completion source: unlike the batch typer run,
      // it retains error trees, so a bare unresolved identifier — the normal state of the
      // very name being completed — still has a tree at the caret to complete against. The
      // batch run remains as the fallback if the driver fails outright.
      val standard =
        interactiveCompletions(text, compilation, caret).or(collectCompletions(typerRun, caret))

      dynamicCompletions(text, compilation, caret).lay(standard): dynamic =>
        Completions(dynamic.replace, dynamic.items + standard.items)

    // `Compiled` runs the post-typer phases (stopping before bytecode generation,
    // so nothing is written to disk) purely to surface later diagnostics.
    val diagnostics =
      if !full then typerDiagnostics else
        frontend(text, compilation): context =>
          context.setSetting
            ( context.settings.YstopBefore, scala.collection.immutable.List("genBCode") )

        ._3

    (metaMap, elaborations, diagnostics, completions, refinements)

  private def frontend
    ( text: Text, compilation: Highlight.Compilation )
    ( stop: Contexts.FreshContext => Contexts.FreshContext )
  :   (Run, Contexts.Context, List[Diagnostic]) =

    // The diagnostics reported, the last of them first.
    var collected: List[Diagnostic] = Nil

    object reporter extends Reporter, UniqueMessagePositions, HideNonSensicalMessages:
      def doReport(diagnostic: CompilerDiagnostic)(using Contexts.Context): Unit =
        val pos = diagnostic.pos.span

        if pos.exists then
          val importance = diagnostic.level match
            case dotty.tools.dotc.interfaces.Diagnostic.ERROR   => Diagnostic.Importance.Error
            case dotty.tools.dotc.interfaces.Diagnostic.WARNING => Diagnostic.Importance.Warning
            case _                                              => Diagnostic.Importance.Info

          val span = Span.offset(pos.start.z, pos.end - pos.start)
          collected = Diagnostic(span, diagnostic.message, importance) :: collected

    object driver extends Driver:
      def context: Contexts.Context =
        val base = initCtx.fresh

        // The trailing empty argument stops the driver from treating an argument
        // list with no source files as a request to print usage and bail out.
        // The argument array crosses in through a Java-side copy: `toArray`'s result
        // carries a read capability the pure formal rejects.
        val args = java.util.ArrayList[String]()

        ("-classpath" :: compilation.classpath :: compilation.arguments + List(""))
        . each: argument =>
          args.add(argument)
          ()

        setup
          ( Universal.cast[scala.Array[String]](args.toArray(new scala.Array[String | Null](0)).nn),
            base )

        . map(_(1)).get

    val base: Contexts.FreshContext = compilation.context().or(driver.context).fresh
    base.setReporter(reporter)
    given context: Contexts.Context = stop(base)

    val source = SourceFile.virtual("<highlighting>", text)
    val run = compilation.compiler().newRun
    run.compileSources(scala.collection.immutable.List(source))

    (run, context, collected.reverse)

  private def syntaxOf(using quotes: scala.quoted.Quotes)(tpe: Types.Type): Syntax =
    Syntax(Universal.cast[quotes.reflect.TypeRepr](tpe))

  // The owner-qualified name of a completion's symbol, in the shape a documentation key takes
  // (`gossamer.Text#length`): `#` after a class or trait, `.` after an object or a package. A
  // top-level definition's `$package` carrier is its package, as Fuel keys it. A member of a
  // method, an anonymous class or a synthetic owner has no stable name, so none is given.
  private def qualifiedName(symbol: Symbols.Symbol)(using Contexts.Context): Optional[Text] =
    def plain(symbol: Symbols.Symbol): Text =
      Universal.toString(symbol.name.stripModuleClassSuffix)

    def recur(symbol: Symbols.Symbol): Optional[Text] =
      val owner: Symbols.Symbol = symbol.owner

      if symbol.isAnonymousClass || symbol.isAnonymousFunction || symbol.is(Flags.Synthetic)
      then Unset
      else if owner.isEffectiveRoot then plain(symbol)
      else if owner.isPackageObject then
        recur(owner.owner).let: prefix => t"$prefix.${plain(symbol)}"
      else if !owner.isClass then
        Unset
      else
        recur(owner).let: prefix =>
          val separator: Text =
            if owner.is(Flags.ModuleClass) || owner.is(Flags.Package) then "." else "#"

          t"$prefix$separator${plain(symbol)}"

    if symbol.exists then recur(symbol) else Unset

  private def completionKind(symbol: Symbols.Symbol)(using Contexts.Context): Completion.Kind =
    if symbol.is(Flags.Extension) then Completion.Kind.Extension
    else if symbol.is(Flags.Package) then Completion.Kind.Package
    else if symbol.is(Flags.Module) then Completion.Kind.Module
    else if symbol.isType then Completion.Kind.Type
    else if symbol.is(Flags.Given) then Completion.Kind.Given
    else if symbol.is(Flags.Method) then Completion.Kind.Method
    else Completion.Kind.Term

  // Completions from a dedicated `InteractiveDriver` run: the presentation compiler's entry
  // point, which types in interactive mode and *retains error trees*, so scope completions
  // work for bare (necessarily unresolved) identifiers in both term and type position — the
  // batch run destroys the enclosing statement's tree in exactly those cases. Any failure
  // degrades to `Unset` and the batch route below takes over.
  private def interactiveCompletions(text: Text, compilation: Highlight.Compilation, caret: Ordinal)
  :   Optional[Completions] =

    try
      val settings =
        ("-classpath" :: compilation.classpath :: compilation.arguments).map(_.nn)
      // stdlib bridge: the presentation compiler's own API takes a `scala.List[String]`.
      val driver = Shim.interactiveDriver(settings.stdlib)
      // The driver resolves the URI as a path, so it must use the `file` scheme, though no
      // file exists there: the source text is supplied directly.
      val uri = java.nio.file.Path.of("/harlequin-highlighting.scala").nn.toUri.nn
      driver.run(uri, text)

      val unit = driver.compilationUnits(uri)

      given context: Contexts.Context =
        dotty.tools.dotc.quoted.QuotesCache.init(driver.currentCtx.fresh.setCompilationUnit(unit))

      given quotes: scala.quoted.Quotes = scala.quoted.runtime.impl.QuotesImpl()(using context)

      val position = SourcePosition(unit.source, Spans.Span(caret.n0))
      val (offset, raw) = interactive.Completion.completions(position)

      val items = raw.flatMap: completion =>
        completion.symbols.map: symbol =>
          Completion
            ( completion.label,
              completionKind(symbol),
              syntaxOf(symbol.info.widenTermRefExpr),
              qualified = qualifiedName(symbol) )

      if items.isEmpty then Unset else Completions(Span.offset(offset.z, 0), items.to(List))

    catch case scala.util.control.NonFatal(_) => Unset

  // Reuse the compiler's interactive completion engine over the typed tree, so we
  // inherit its full behaviour — direct members, inherited members, extension
  // methods (all four resolution routes), implicit-conversion members and givens.
  private def collectCompletions(run: Run, caret: Ordinal): Completions =
    val unit = run.units.head

    given context: Contexts.Context =
      dotty.tools.dotc.quoted.QuotesCache.init(run.runContext.fresh.setCompilationUnit(unit))

    given quotes: scala.quoted.Quotes = scala.quoted.runtime.impl.QuotesImpl()(using context)

    val position = SourcePosition(unit.source, Spans.Span(caret.n0))
    val (offset, raw) = dotty.tools.dotc.interactive.Completion.completions(position)

    val items = raw.flatMap: completion =>
      completion.symbols.map: symbol =>
        Completion
          ( completion.label,
            completionKind(symbol),
            syntaxOf(symbol.info.widenTermRefExpr),
            qualified = qualifiedName(symbol) )

    Completions(Span.offset(offset.z, 0), items.to(List))

  // Members reached through a `Dynamic` receiver are not symbols, so the interactive engine
  // cannot offer them; but the receiver's refined type often determines them fully (Xenophile's
  // `Foreign`, say, records the foreign type in its `Topic` refinement). If the caret sits on a
  // member selection whose qualifier derives from `scala.Dynamic`, find the base `Dynamic`
  // type's companion object and — if it implements `prophesy.Completable` — load it
  // reflectively in this JVM (as Xenophile loads its grammars at macro time) and ask it which
  // members the refinement admits.
  //
  // The qualifier's type comes from a dedicated typer run over the source with `.partial`
  // excised: in the main run the very selection being completed is usually an error (the
  // partial name is no member — a macro-checked `selectDynamic` halts on it), and the error
  // destroys the statement's typed tree, taking the qualifier with it. Truncated, the
  // statement is just the qualifier expression, which types. Any failure — an untyped
  // qualifier, no companion, a companion that is not `Completable`, a provider exception —
  // degrades to `Unset`, never an error.
  private def dynamicCompletions(text: Text, compilation: Highlight.Compilation, caret: Ordinal)
  :   Optional[Completions] =

    val content = Primitive.toCharArray(text)
    val point = caret.n0.min(content.length)
    val start = Fragment.identifierStart(text, point)

    // A member selection needs a `.` before the partial name, and a qualifier before that.
    if start < 2 || content(start - 1) != '.' then Unset else
      val prefix: Text = String(content, start, point - start)

      val truncated: Text =
        t"${String(content, 0, start - 1)}${String(content, point, content.length - point)}"

      val (run, _, _) =
        frontend(truncated, compilation): context =>
          // stdlib bridge: dotc's `setSetting` takes a `scala.List[String]`.
          context.setSetting(context.settings.YstopAfter, List("typer").stdlib)

      val unit = run.units.head

      given context: Contexts.Context =
        dotty.tools.dotc.quoted.QuotesCache.init(run.runContext.fresh.setCompilationUnit(unit))

      given quotes: scala.quoted.Quotes = scala.quoted.runtime.impl.QuotesImpl()(using context)

      // The qualifier is the OUTERMOST `Dynamic`-typed, error-free term tree ending exactly at
      // the removed `.` — a macro-expanded qualifier (an `Inlined` chain such as Xenophile's)
      // contains call-site-spanned inner trees of unrelated types, so neither "deepest" nor
      // type-agnostic selection would find the expansion's own refined type.
      val qualifierEnd = start - 1

      var qualifier: Optional[ast.tpd.Tree] = Unset

      object finder extends ast.tpd.TreeTraverser:
        def traverse(tree: ast.tpd.Tree)(using Contexts.Context): Unit =
          val matches =
            tree.span.exists && tree.span.end == qualifierEnd && tree.isTerm &&
              !tree.tpe.isError && tree.tpe.derivesFrom(Symbols.defn.DynamicClass)

          if matches then
            val wider = qualifier.let: previous => tree.span.start < previous.span.start

            if wider.or(true) then qualifier = tree

          traverseChildren(tree)

      finder.traverse(unit.tpdTree)

      qualifier.lay(Unset): tree =>
        import quotes.reflect.*

        val repr = Universal.cast[TypeRepr](tree.tpe.widen)
        val dynamicClass = Symbol.requiredClass("scala.Dynamic")

        if !repr.derivesFrom(dynamicClass) then Unset else
          // The base classes that introduce `Dynamic`, tried in linearization order: the first
          // whose companion loads and implements `Completable` provides the completions.
          val candidates = repr.baseClasses.filter: cls =>
            !Universal.eq(cls, dynamicClass) && cls.typeRef.derivesFrom(dynamicClass) &&
              cls.companionModule.exists

          val provided = candidates.view.map: cls =>
            try
              // The module class's full name is the JVM binary name (already `$`-suffixed);
              // its singleton is the static `MODULE$` field.
              val module =
                Class.forName(cls.companionModule.moduleClass.fullName).nn
                . getField("MODULE$").nn
                . get(null).nn

              module match
                case completable: prophesy.Completable =>
                  val items =
                    completable.completions(repr, prefix).filter(_.name.starts(prefix))

                  if items.nil then Unset
                  else Completions(Span.offset(start.z, prefix.length), items)

                case _ =>
                  Unset

            catch case scala.util.control.NonFatal(_) => Unset

          provided.collectFirst { case completions: Completions => completions }.optional

  // The typed trees of a run, under the run's own context: the compilation advanced the
  // compiler's periods, so denotations created during typing are only valid relative to it.
  private def rootsOf(run: Run): List[ast.tpd.Tree] = List.from(run.units.map(_.tpdTree))

  private def collectTypes(run: Run): Map[(Int, Int), Syntax] =
    typesOf(rootsOf(run))(using run.runContext)

  private def collectElaborations(run: Run): Map[(Int, Int), prophesy.Elaboration] =
    elaborationsOf(rootsOf(run))(using run.runContext)

  private def collectRefinements(run: Run): Map[(Int, Int), Refinement] =
    refinementsOf(rootsOf(run))(using run.runContext)

  private def ignored(name: Names.Name): Boolean =
    Universal.eq(name, StdNames.nme.ERROR) || Universal.eq(name, StdNames.nme.CONSTRUCTOR)

  private def typesOf(roots: List[ast.tpd.Tree])(using outer: Contexts.Context)
  :   Map[(Int, Int), Syntax] =

    // The reflection API needs a quote cache in the context property (normally installed by
    // macro expansion).
    given context: Contexts.Context = dotty.tools.dotc.quoted.QuotesCache.init(outer.fresh)
    given quotes: scala.quoted.Quotes = scala.quoted.runtime.impl.QuotesImpl()(using context)

    val types: Registry.Shared[(Int, Int), Syntax] = Registry.Shared()

    // Highlighting must never fail on a type Stenography can't render; such a
    // token simply carries no type metadata.
    def record(start: Int, end: Int, tpe: Types.Type): Unit =
      if tpe.exists then
        try
          val syntax = syntaxOf(tpe)
          types(_((start, end)) = syntax)

        catch case scala.util.control.NonFatal(_) => ()

    object traverser extends ast.tpd.TreeTraverser:
      import ast.tpd.*

      def traverse(tree: Tree)(using Contexts.Context): Unit =
        tree match
          case tree: ValOrDefDef if tree.nameSpan.exists && !ignored(tree.name) =>
            record(tree.nameSpan.start, tree.nameSpan.end, tree.tpt.tpe)

          case tree: Select if tree.nameSpan.exists && !ignored(tree.name) =>
            record(tree.nameSpan.start, tree.nameSpan.end, tree.tpe)

          case tree: Ident if tree.span.exists && !ignored(tree.name) =>
            record(tree.span.start, tree.span.end, tree.tpe)

          case tree: TypeTree if tree.span.exists =>
            record(tree.span.start, tree.span.end, tree.tpe)

          case _ =>
            ()

        traverseChildren(tree)

    roots.each: root => traverser.traverse(root)

    types(_.snapshot())

  // The call sites the typer elaborated beyond their source text, keyed — like
  // `typesOf` — by the callee token's offsets, so each attaches to the token the user
  // hovers. The dotc tree crosses into the reflection API by the same cast `syntaxOf` uses
  // for types.
  private def elaborationsOf(roots: List[ast.tpd.Tree])(using outer: Contexts.Context)
  :   Map[(Int, Int), prophesy.Elaboration] =

    given context: Contexts.Context = dotty.tools.dotc.quoted.QuotesCache.init(outer.fresh)
    given quotes: scala.quoted.Quotes = scala.quoted.runtime.impl.QuotesImpl()(using context)

    val found: Registry.Shared[(Int, Int), prophesy.Elaboration] = Registry.Shared()

    roots.each: root =>
      prophesy.Elaboration.scan(Universal.cast[quotes.reflect.Tree](root)).each: elaboration =>
        found(_((elaboration.start, elaboration.end)) = elaboration)

    found(_.snapshot())

  // What the typed tree says each name is: the sort and the qualities of the symbol a
  // definition makes, and of the symbol a usage refers to, by the name's offsets. The table
  // of sorts is the parse's, read from a symbol's flags; the qualities are those written on
  // the symbol's declaration, with what only typing knows of it.
  private def refinementsOf(roots: List[ast.tpd.Tree])(using Contexts.Context)
  :   Map[(Int, Int), Refinement] =

    import Symbols.*

    val capability: Symbol = getClassIfDefined("scala.caps.Capability")

    def sortOf(symbol: Symbol): Token.Sort =
      import Token.Sort.*

      val enumerated = symbol.is(Flags.Enum)

      if symbol.is(Flags.Package) then Package
      else if symbol.isType then
        if symbol.is(Flags.Param) then TypeParameter
        else if symbol.isClass then
          if symbol.is(Flags.ModuleClass) then
            if enumerated then EnumCase else if symbol.is(Flags.Given) then Given else Object
          else if symbol.is(Flags.Trait) then Trait
          else if enumerated then (if symbol.is(Flags.Case) then EnumCase else Enum)
          else Class
        else if symbol.is(Flags.Opaque) then OpaqueType
        else Type
      else if symbol.is(Flags.Module) then
        if enumerated then EnumCase else if symbol.is(Flags.Given) then Given else Object
      else if symbol.is(Flags.Method) then
        if symbol.is(Flags.Given) then Given
        else if symbol.is(Flags.ExtensionMethod) then Extension
        else Def
      else if symbol.is(Flags.Param) then Parameter
      else if symbol.is(Flags.Given) then Given
      else if enumerated then EnumCase
      else if symbol.is(Flags.Mutable) then Var
      else Val

    // A capture set which was written is an annotation of the type as it was declared: those
    // which capture checking infers are not there after the typer.
    def retaining(tpe: Types.Type): Boolean = tpe match
      case Types.AnnotatedType(parent, annotation) =>
        Primitive.startsWith(Universal.toString(annotation.symbol.name), "retains") ||
          retaining(parent)

      case tpe: Types.ExprType     => retaining(tpe.resType)
      case tpe: Types.MethodOrPoly => retaining(tpe.finalResultType)
      case _                       => false

    def capable(symbol: Symbol): Boolean =
      val derived: Symbol =
        if symbol.isClass then symbol
        else if symbol.isTerm then symbol.info.finalResultType.classSymbol
        else NoSymbol

      symbol.isTerm && retaining(symbol.info)
      || capability.exists && derived.exists && derived.derivesFrom(capability)

    def qualitiesOf(symbol: Symbol): List[Token.Quality] =
      import Token.Quality.*

      // What the compiler makes lazy, abstract or mutable without its having been written is
      // left out: an object and a given are lazy, an enumeration is abstract, and a method
      // which consumes its receiver is one which updates it.
      val module = symbol.is(Flags.Module)
      val enumerated = symbol.is(Flags.Enum)
      val flagged: List[Token.Quality] = flagQualities.filter { (flag, _) => symbol.is(flag) }.map(_(1))
      def when(condition: Boolean, quality: Token.Quality): List[Token.Quality] =
        if condition then List(quality) else Nil

      val consumed = symbol.annotations.exists: annotation =>
        Universal.toString(annotation.symbol.name) == "consume"

      // A parameter's `into[Heir]` is `Heir` with an annotation, once it has been typed.
      def converted(tpe: Types.Type): Boolean = tpe match
        case Types.AppliedType(constructor, _) =>
          Universal.toString(constructor.typeSymbol.name) == "into"

        case Types.AnnotatedType(_, annotation) =>
          Universal.toString(annotation.symbol.name) == "$into"

        case _ =>
          false

      val into = symbol.is(Flags.Param) && symbol.isTerm && converted(symbol.info)

      flagged
      + when(symbol.is(Flags.Lazy) && !module && !symbol.is(Flags.Given), Lazy)
      + when(symbol.isClass && symbol.is(Flags.Abstract) && !symbol.is(Flags.Trait) && !enumerated, Abstract)
      + when(symbol.is(Flags.Method) && symbol.is(Flags.Mutable) && !consumed, Update)
      + when(consumed, Consume)
      + when(into && !symbol.is(Flags.Into), Into)
      + when(symbol.owner.isTerm && !symbol.is(Flags.Param), Local)
      + when(symbol.isDeprecated, Deprecated)
      + when(!symbol.is(Flags.Package) && !symbol.isDefinedInCurrentRun, Library)
      + when(capable(symbol), Capability)

    // A symbol whose flags or type cannot be read — one in error, or one whose completion
    // fails — says nothing, and highlighting goes on.
    def refinement(symbol: Symbol): Optional[Refinement] =
      if !symbol.exists then Unset else
        try
          // A companion which the compiler made has no name of its own in the source: the name
          // which refers to it is its class's, an enumeration's or a case class's.
          val made = symbol.is(Flags.Module) && symbol.is(Flags.Synthetic)
          val subject = if made && symbol.companionClass.exists then symbol.companionClass else symbol

          Refinement(sortOf(subject), qualitiesOf(subject))

        catch case scala.util.control.NonFatal(_) => Unset

    val usages: Registry.Shared[(Int, Int), Refinement] = Registry.Shared()
    val bindings: Registry.Shared[(Int, Int), Refinement] = Registry.Shared()

    object traverser extends ast.tpd.TreeTraverser:
      import ast.tpd.*

      def traverse(tree: Tree)(using Contexts.Context): Unit =
        tree match
          // A definition the compiler made has no name in the source, though it may have the
          // position of one which has: a case class's companion, say.
          case tree: MemberDef
            if tree.nameSpan.exists && !ignored(tree.name) && !tree.symbol.is(Flags.Synthetic) =>

            refinement(tree.symbol).let: found =>
              bindings(_((tree.nameSpan.start, tree.nameSpan.end)) = found)

          case tree: Bind if tree.nameSpan.exists =>
            refinement(tree.symbol).let: found =>
              bindings(_((tree.nameSpan.start, tree.nameSpan.end)) = found)

          case tree: Select if tree.nameSpan.exists && !ignored(tree.name) =>
            refinement(tree.symbol).let: found =>
              usages(_((tree.nameSpan.start, tree.nameSpan.end)) = found)

          case tree: Ident if tree.span.exists && !ignored(tree.name) =>
            refinement(tree.symbol).let: found =>
              usages(_((tree.span.start, tree.span.end)) = found)

          case _ =>
            ()

        traverseChildren(tree)

    roots.each: root => traverser.traverse(root)

    // A definition's own symbol is what its name is, whatever else was found at its position.
    bindings(_.snapshot()).each: (span, found) =>
      usages(_(span) = found)

    usages(_.snapshot())

  object Token:
    import anticipation.*
    import denominative.*
    import gossamer.*
    import spectacular.*
    import stenography.*
    import vacuous.*

    val Newline: Token = Token("\n", Accent.Unparsed)
    given showable: Token is Showable = _.text

    // The `Showable` above is the token's text alone, which is what a rendered source listing
    // needs, but it hides the accent, span and role — the state a reader of highlighted source
    // is usually checking. Inspection shows each field, in product form. A `Meta` wraps a
    // `Syntax`, whose textual form needs an `Imports` context which inspection cannot supply, so
    // a present `Meta` is shown as `｢Meta｣`, without its type.
    given inspectable: [token <: Token] => token is Inspectable = token =>
      val meta = if token.meta.present then "｢Meta｣" else "○"
      val role = token.role.lay("○"): role => t"｢${role.inspect}｣"

      val sort = token.sort.lay("○"): sort => t"｢${sort.inspect}｣"

      val qualities =
        if token.qualities.nil then "○"
        else t"｢${Quality.all.filter(token.qualities.has(_)).map(_.inspect).join(", ")}｣"

      val fields =
        t"text:${token.text.inspect} ╱ accent:${token.accent.inspect} ╱ meta:$meta"

      t"Token($fields ╱ span:${token.span.inspect} ╱ role:$role ╱ sort:$sort ╱ qualities:$qualities)"

    // `elaboration` is present on a callee token whose call the typer elaborated beyond its
    // source text: inferred type arguments or synthesized `using` arguments.
    case class Meta(tpe: Syntax, elaboration: Optional[prophesy.Elaboration] = Unset)
    derives Discernible

    object Role:
      import anticipation.*
      import gossamer.*
      import spectacular.*

      given showable: Role is Showable = _.identifier.lower

    // The role of a term or type token: whether it is a `Binding` (a `val`/`def`/parameter or
    // pattern name, a class/type/type-parameter definition) or a `Usage` referring to one
    // bound elsewhere; or a `Capture`, a usage which stands in a capture set (`^{io}`), where
    // it names a capability a type retains and is not evaluated. It is `Unset` on tokens that
    // are neither terms nor types (keywords, literals, punctuation). A styling policy may, for
    // example, render bindings in italic, or give captures a color of their own.
    enum Role:
      import anticipation.*
      import gossamer.*
      import spectacular.*

      case Binding, Usage, Capture

    object Sort:
      import anticipation.*
      import gossamer.*
      import spectacular.*

      given showable: Sort is Showable = _.identifier.lower

    // What a name is: `Unset` on a token which is not a name. A binding has its sort from the
    // parse alone, by what is written where it is declared. A usage has none at
    // `Highlight.Depth.Tokenized`, since the parser cannot know what it refers to, and at
    // `Typechecked` has that of the symbol it refers to. Typing may make a binding's sort more
    // particular — a `Val` which turns out to be a `Parameter` — and never changes it otherwise.
    //
    // An `EnumCase` is a case of an enumeration, however it is written; a `Given` is a given
    // instance, whether it is a value, a method or an object; an `Extension` is a method of
    // an `extension`; and a `Parameter` is a term's, a type's being a `TypeParameter`.
    enum Sort derives Discernible:
      import anticipation.*
      import gossamer.*
      import spectacular.*

      case Package, Class, Trait, Object, Enum, EnumCase, Type, OpaqueType, TypeParameter, Val, Var,
          Def, Given, Extension, Parameter

    object Quality:
      import anticipation.*
      import gossamer.*
      import spectacular.*

      given showable: Quality is Showable = _.identifier.lower

      // The qualities of a token which has none, as nearly every token has: one set for all of
      // them, since a token is made for every word and space of a source.
      private[harlequin] val none: Set[Quality] = Set()

      // Every quality, in the order of its declaration: the order a set of them is shown in.
      private[harlequin] val all: List[Quality] =
        List
          ( Lazy, Inline, Transparent, Open, Infix, Into, Given, Abstract, Erased, Tracked, Consume,
            Update, Local, Capability, Deprecated, Library )

    // A modifier a name has. The first twelve are written on its declaration: `Given` is also
    // that of a parameter of a `using` clause, and there is none for `var` or `opaque`, which
    // are sorts. `Local` is where the declaration stands: within a block, and neither a member
    // nor a parameter. The last three are known only by typing: `Capability`, that the name's
    // declared type has a capture set, or that its class derives from `caps.Capability`;
    // `Deprecated`; and `Library`, that it was not defined in the source being highlighted.
    //
    // A binding has what is written on it at `Highlight.Depth.Tokenized`, and a usage has the
    // qualities of what it refers to at `Typechecked`, where a binding may gain some and loses
    // none. A token which is a modifier's own word has the quality the word names.
    enum Quality derives Discernible:
      import anticipation.*
      import gossamer.*
      import spectacular.*

      case Lazy, Inline, Transparent, Open, Infix, Into, Given, Abstract, Erased, Tracked, Consume,
          Update, Local, Capability, Deprecated, Library

  // `span` locates the token in its `SourceCode`: a `Line`-mode `Span` carrying the
  // token's 0-based line and column and its length. It is `Span.empty` until the
  // token is placed into a `SourceCode`'s line grid. `role` distinguishes a binding from a
  // usage for term (`Term`) and type (`Typal`) tokens, and is `Unset` for all others. `sort`
  // says what a name is, and `qualities` which modifiers it has (see `Token.Sort` and
  // `Token.Quality`): a renderer which has one legend for an editor, a terminal and the web
  // reads the three together.
  case class Token
    ( text:      Text,
      accent:    Accent,
      meta:      Optional[Token.Meta] = Unset,
      span:      Span                 = Span.empty,
      role:      Optional[Token.Role] = Unset,
      sort:      Optional[Token.Sort] = Unset,
      qualities: Set[Token.Quality]   = Token.Quality.none ) derives Discernible:
    import anticipation.*
    import denominative.*
    import gossamer.*
    import rudiments.*
    import vacuous.*

    def length: Int = text.length

    def snip(point: Int): (Token, Token) =
      ( Token(text.keep(point), accent, meta, span, role, sort, qualities),
        Token(text.skip(point), accent, meta, span, role, sort, qualities) )

case class SourceCode
  ( language:    ProgrammingLanguage,
    offset:      Int,
    lines:       Array[List[SourceCode.Token]]^{},
    focus:       Optional[Span] = Unset,
    diagnostics: List[Diagnostic] = Nil,
    completions: Optional[Completions] = Unset ):
  import SourceCode.Token

  def lastLine: Int = offset + lines.length - 1
  def apply(line: Int): List[Token] = lines.readUnchecked(line - offset)

  def extract(range: Span): SourceCode =
    val startLine = range.startLine.lay(0)(_.n0)
    val endLine = range.endLine.lay(startLine)(_.n0)

    if startLine != endLine
    then fragment(startLine, (endLine + 2).min(lastLine), range)
    else fragment(startLine, (endLine + 1).min(lastLine), range)

  def fragment(startLine: Int, endLine: Int, focus: Optional[Span] = Unset): SourceCode =
    SourceCode
      ( language,
        startLine,
        lines.segment((startLine - offset).z till (endLine - offset + 1).z),
        focus )
