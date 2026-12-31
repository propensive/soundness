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
package anthology.driver

import java.net.URI
import java.nio.file as jnf
import java.util.concurrent as juc
import java.util.function as juf

import dotty.tools.dotc as dtd
import dotty.tools.dotc.ast.{tpd, untpd}
import dotty.tools.dotc.core.Contexts.{Context, ContextBase}
import dotty.tools.dotc.core.Phases.Phase
import dotty.tools.dotc.core.StdNames.nme
import dotty.tools.dotc.core.Types.Type
import dotty.tools.dotc.interactive as dtdn
import dotty.tools.dotc.parsing.{Parser, Parsers, Scanners, Tokens}
import dotty.tools.dotc.reporting.*
import dotty.tools.dotc.transform.
  { CheckInlineTraits, CookComments, Pickler, PostSpecializeInlineTraits, PostTyper, SetRootTree,
    SpecializeInlineTraits, UnrollDefinitions }
import dotty.tools.dotc.typer.TyperPhase
import dotty.tools.dotc.util.{SourceFile, Spans}
import dotty.tools.io as dtio

// What keeps a compiler for an editor, for `anthology.Scalac.Interactive`: the compiler's own
// `InteractiveDriver`, which types one file at a time and keeps what it typed, with a phase of
// its own between the parser and the typer, a thread of its own, and a way to stop a run. Like
// `Driver`, it is written against the compiler, the Scala library and the JDK alone, and is
// defined in whichever classloader holds the compiler.
//
// It has two interfaces. A tool in another classloader holds it as the JDK function it is, and
// sends it `Pojo`s:
//
//     ["Version", []]                               -> the compiler's version
//     ["Open", [[argument, ...], [source, ...]]]    -> whether the arguments were accepted
//     ["Open", [[argument, ...], [source, ...], pickling]]
//     ["Parse", [path, text]]                       -> [notice, ...]
//     ["Type", [path, text]]                        -> an outcome
//     ["Close", [path]]                             -> an outcome
//     ["Cancel", []]                                -> whether a run was in progress
//     ["Ask", [bytes]]                              -> bytes, from the analysis
//     ["Post", [bytes]]                             -> true, at once
//     ["Tasty", [path]]                             -> [[[class, bytes], ...]], or []
//     ["Shut", []]                                  -> true
//
// where a source is `[path, [text]]` for a buffer, or `[path, []]` for a file to be read from
// disk when it is wanted; an outcome is `["Finished", [[notice, ...]]]`, `["Cancelled", []]`, or
// `["Failed", [message]]`, or for a source which was closed and not typed again
// `["Closed", []]`; and a notice is what `Driver` sends as `Noticed`. `pickling` is whether the
// session is to make the TASTy of what it types, which `Tasty` then answers for a source, and
// answers nothing for one which no run has finished for.
//
// The function which is sent with `Open` is kept for as long as the session is open, and is
// given, as bytes, whatever the analysis has to tell the tool which the tool did not ask
// (`tell`): that a run has finished, or the answer to something it was sent with `Post`, which
// does not wait for the session's thread as `Ask` does.
//
// Code which is linked against the same compiler, an `Analysis` or a tool which shares the
// compiler's classloader, calls its methods, which take and give the compiler's own values:
// trees, contexts, types. Those which touch the typer's state run on the session's thread,
// whichever thread calls them, and `ask` runs any function there.
//
// The thread is the session's own because the compiler binds a context base to the thread of
// its first run, and because typing recurses deeply: the thread has a stack to suit, which a
// caller's thread need not have. `parse` is the exception. It has a context base of its own,
// which no typing holds, so a text can be parsed while a run is in progress.
object Interactive:
  // What a run made of a file: the compiler's own account of how it ended.
  type Outcome = dtdn.InteractiveDriver.Outcome

  // A text as the parser read it: its tree, with whatever it could not read reported in
  // `diagnostics`, and its tokens, as `(start, end, token)` for each, where `token` is one of
  // the compiler's `Tokens`.
  final class Parsed
    ( val source:      SourceFile,
      val tree:        untpd.Tree,
      val tokens:      Array[(Int, Int, Int)],
      val diagnostics: List[Diagnostic],
      val context:     Context ):

    // The statements which were read: those of the source, within whatever packages it names,
    // or those of the part which was parsed.
    def statements: List[untpd.Tree] =
      def within(tree: untpd.Tree): List[untpd.Tree] = tree match
        case untpd.Thicket(trees)        => trees.flatMap(within)
        case untpd.PackageDef(_, trees)  => trees.flatMap(within)
        case tree                        => List(tree)

      within(tree)

  // A tree typed at a place, and what the typer reported of it. `context` is the one it was
  // typed in, under which its types are read.
  final class Typed(val tree: tpd.Tree, val diagnostics: List[Diagnostic], val context: Context)

  // What stops the run in progress. It is a value apart from the session, which another thread
  // may hold: the thread which reads an editor's next edit, while the session's types the last.
  final class Canceller private[Interactive] (session: Interactive):
    // Whether a run was in progress, or about to begin, and has been told to stop.
    def cancel(): Boolean = session.cancel()

  // The stack of the session's thread. Typing a deeply nested expression recurses as deeply,
  // and a thread's default stack is exhausted by sources which are not unusual.
  private val stack: Long = 512L*1024*1024

  private def text(value: Object | Null): String = value match
    case string: String => string
    case _              => throw IllegalArgumentException("anthology: a string was expected")

  // The phase between the parser and the typer, which gives the tree to be typed in place of
  // the one which was parsed. The compiler is made while the driver is constructed, before the
  // driver has a field of its own to read, so the function is kept apart from both.
  private final class Replacement:
    @volatile var function: ((untpd.Tree, Context) => untpd.Tree) | Null = null

  private final class Replace(replacement: Replacement) extends Phase:
    def phaseName: String = "anthologyReplace"
    override def isCheckable: Boolean = false

    protected def run(using context: Context): Unit =
      val function = replacement.function

      if function != null then
        val unit = context.compilationUnit
        unit.untpdTree = function(unit.untpdTree, context)

  // A run ends when the source is typed, unless the session is `pickling`: it then goes on as
  // a whole compilation would, as far as the phase which makes TASTy, by those phases between
  // which change what is pickled. The capture checker is not one of them, nor is anything
  // which reports to a build tool. They are skipped, as they are in a compilation, for a
  // source the typer reported an error in.
  private final class Engine
    ( settings:    List[String],
      sources:     dtdn.CachedLogicalPackage,
      replacement: Replacement,
      pickling:    Boolean )
  extends dtdn.InteractiveDriver(settings, sources, lazySourcePath = true):

    override protected def newCompiler(using Context): dtd.Compiler =
      new dtdn.InteractiveCompiler:
        override def phases: List[List[Phase]] =
          val frontend: List[List[Phase]] =
            List(List(new Parser), List(new Replace(replacement)), List(new TyperPhase))

          val pickler: List[List[Phase]] =
            if !pickling then List(List(new SetRootTree)) else
              List
                ( List(new PostTyper),
                  List(new UnrollDefinitions),
                  List(new SetRootTree),
                  List(new CheckInlineTraits),
                  List(new SpecializeInlineTraits),
                  List(new PostSpecializeInlineTraits),
                  List(new Pickler) )

          frontend ++ pickler ++ List(List(new CookComments))

    // The arguments, processed into a context of the given base: for the parser, which reads
    // the language features and the source version from it.
    def configure(root: Context): Option[Context] = setup(settings.toArray, root).map(_(1))

  // The package of each of a module's sources, which is how the compiler finds one which is not
  // open: it reads the source, and no class file which an earlier compilation left. A source
  // is entered in every package it has a top-level definition in, as the compiler's own
  // provider enters the sources of a source path.
  private def packages(files: List[dtio.AbstractFile])(using context: Context)
  :   dtdn.LogicalPackage =

    val root = new dtdn.ParsedLogicalPackage("", None)

    def name(tree: untpd.Tree): String = tree match
      case untpd.Ident(name) =>
        if name == nme.ROOT || name == nme.EMPTY_PACKAGE || name == nme.EMPTY then ""
        else Universal.toString(name)

      case untpd.Select(qualifier, selected) =>
        val prefix = name(qualifier)
        val last = Universal.toString(selected)
        if prefix.isEmpty then last else prefix+"."+last

      case _ =>
        ""

    def enter(file: dtio.AbstractFile, tree: untpd.Tree, current: dtdn.ParsedLogicalPackage)
    :   Unit =

      tree match
        case untpd.Thicket(trees) =>
          trees.foreach(enter(file, _, current))

        case tree: untpd.PackageDef =>
          val nested =
            name(tree.pid).split('.').foldLeft(current): (current, part) =>
              if part == null || part.isEmpty then current else current.enterPackage(part)

          tree.stats.foreach(enter(file, _, nested))

        case _: untpd.MemberDef | _: untpd.Export | _: untpd.ExtMethods =>
          current.enterSource(file)

        case _ =>
          ()

    files.foreach: file =>
      // A source which cannot be read, or parsed even in outline, defines nothing which
      // another source could find. What the parser reports of it is kept from the compiler's
      // own reporter, which prints, and is dropped: a source which is open is half-written
      // much of the time, and `parse` gives its errors to whoever asks for them.
      try
        val source = context.getSource(file)
        val quiet = context.fresh.setSource(source).setReporter(new StoreReporter(null))
        val outline = new Parsers.OutlineParser(source)(using quiet)
        enter(file, outline.parse(), root)
      catch case _: Exception => ()

    root

class Interactive(analysis: Object | Null)
extends juf.BiFunction[Object, juf.Function[Object, Object], Object]:
  import Interactive.*

  private val replacement: Replacement = new Replacement
  private var engine: Engine | Null = null
  private var parsing: Context | Null = null

  // What hears the analysis, if the session was opened with something to hear it.
  @volatile private var listener: juf.Consumer[Array[Byte]] | Null = null

  // The names sources were given, by the paths the compiler knows them by.
  private val names: juc.ConcurrentSkipListMap[String, String] = new juc.ConcurrentSkipListMap()

  // Whether a run has been asked for and has not yet ended, and whether it has been told to
  // stop: so that a cancellation which arrives before the run has begun is not lost.
  @volatile private var pending: Boolean = false
  @volatile private var abandoned: Boolean = false

  private val tasks: juc.LinkedBlockingQueue[juc.FutureTask[Object]] =
    new juc.LinkedBlockingQueue()

  @volatile private var live: Boolean = true

  // Whether the thread which asks is the session's own.
  private val within: ThreadLocal[java.lang.Boolean] = new ThreadLocal()

  private val thread: Thread =
    val runnable: Runnable = () =>
      within.set(java.lang.Boolean.TRUE)

      while live do
        val task = tasks.poll(1, juc.TimeUnit.SECONDS)
        if task != null then task.run()

    val thread = new Thread(null, runnable, "anthology-interactive", stack)
    thread.setDaemon(true)
    thread.start()
    thread

  // Runs `action` on the session's thread, and returns or throws what it does. Called on that
  // thread, by a function which `ask` is already running, it runs at once.
  private def on[result](action: () => result): result =
    if within.get() != null then action() else
      val task = new juc.FutureTask[Object](() => Universal.cast[Object](action()))
      tasks.put(task)

      try Universal.cast[result](task.get())
      catch case error: juc.ExecutionException => throw error.getCause.nn

  private def driver: Engine =
    val engine = this.engine
    if engine == null then throw IllegalStateException("anthology: the session is not open")
    engine

  private def uri(name: String): URI = jnf.Paths.get(name).nn.toAbsolutePath.nn.toUri.nn

  private def path(name: String): String =
    val path = Universal.toString(jnf.Paths.get(name).nn.toAbsolutePath)
    names.put(path, name)
    path

  // The name a source was given, for the path the compiler reports of it.
  def name(path: String): String =
    val name = names.get(path)
    if name == null then path else name

  // Makes the compiler. `arguments` are its command line, without sources; `buffers` are the
  // sources of the module which are open, by name, with their text; and `files` those which
  // are to be read from disk when another source refers to what they define. It answers
  // whether the compiler accepted the arguments.
  def open
    ( arguments: List[String], buffers: List[(String, String)], files: List[String] )
  :   Boolean =

    open(arguments, buffers, files, null)

  // As `open`, with what is to hear the session's analysis: `listener` is given whatever the
  // analysis tells the tool (`tell`), on whichever thread it is told from, for as long as the
  // session is open.
  def open
    ( arguments: List[String],
      buffers:   List[(String, String)],
      files:     List[String],
      listener:  juf.Consumer[Array[Byte]] | Null )
  :   Boolean =

    open(arguments, buffers, files, listener, false)

  // As `open`, for a session which, if it is `pickling`, makes the TASTy of each source it
  // types (`tasty`). A run of such a session does what a compilation does between its typer
  // and its pickler, so the tree it keeps of a source is the tree as those phases left it, and
  // it reports what they report.
  def open
    ( arguments: List[String],
      buffers:   List[(String, String)],
      files:     List[String],
      listener:  juf.Consumer[Array[Byte]] | Null,
      pickling:  Boolean )
  :   Boolean =

    on: () =>
      val sources: List[dtio.AbstractFile] =
        buffers.map: (name, text) =>
          new dtio.VirtualFile(path(name), text.getBytes("UTF-8").nn)
        ++ files.map: name =>
          new dtio.PlainFile(dtio.Path(jnf.Paths.get(path(name)).nn))

      val logical =
        new dtdn.CachedLogicalPackage
          ( context ?=> if sources.isEmpty then None else Some(packages(sources)(using context)) )

      // The sources' packages are asked for only by a compiler which is told to load its
      // source path by package, and not by directory.
      val engine =
        new Engine("-Ylogical-package-loading" :: arguments, logical, replacement, pickling)

      // The parser's context is of a base of its own, and is given the same arguments.
      engine.configure(new ContextBase().initialCtx.fresh) match
        case None =>
          false

        case Some(context) =>
          this.parsing = context
          this.engine = engine
          this.listener = listener

          analysis match
            case analysis: Analysis => analysis.opened(this)
            case _                  => ()

          true

  // The compiler's version, as it reports itself.
  def version: String = Driver.version

  // The context of the last run, at the typer: what a typed tree's symbols are read under.
  // It is good on the session's thread, until the next run.
  def context: Context = driver.currentCtx

  // The unit a finished run made of a source, and the tree it typed: `null` for a source no
  // run has finished for, or which has been closed.
  def unit(name: String): dtd.CompilationUnit | Null =
    driver.compilationUnits.getOrElse(uri(name), null)

  def tree(name: String): tpd.Tree | Null =
    val unit = this.unit(name)
    if unit == null then null else unit.tpdTree

  // The TASTy of the source `name`, as its last finished run typed it: that of each top-level
  // class the source defines, by the class's binary name, in the order of the names. It is
  // `null` for a source which no run has finished for, or which has been closed, and empty for
  // one whose run reported an error, or whose session was not opened to pickle.
  def tasty(name: String): List[(String, Array[Byte])] | Null =
    on: () =>
      val unit = this.unit(name)

      if unit == null then null else
        given Context = driver.currentCtx

        // An object's TASTy is under the name of the class it would be the companion of.
        unit.pickled.toList.map: (symbol, bytes) =>
          val name = symbol.binaryClassName
          (if symbol.is(dtd.core.Flags.Module) then name.stripSuffix("$") else name, bytes())

        . sortBy(_(0))

  // Parses `text`, as the whole of a source, in the parser's own context: it may be called
  // from any thread, and while a run is in progress.
  def parse(name: String, text: String): Parsed = parse(name, text, 0, text.length, true)

  // Parses the part of `text` from `start` to `end`, as statements of a template: definitions
  // with their modifiers, expressions, imports. Positions are those of the whole text.
  def parse(name: String, text: String, start: Int, end: Int): Parsed =
    parse(name, text, start, end, false)

  private def parse(name: String, text: String, start: Int, end: Int, whole: Boolean): Parsed =
    val base = parsing
    if base == null then throw IllegalStateException("anthology: the session is not open")

    Universal.synchronized(replacement):
      val reporter = new StoreReporter(null) with UniqueMessagePositions
      val source = SourceFile.virtual(path(name), text)

      // A tree takes its source from the context it is made in.
      given context: Context = base.fresh.setReporter(reporter).setSource(source)
      val tree: untpd.Tree =
        if whole then new Parsers.Parser(source).parse()
        else untpd.Thicket(new Parsers.Parser(source, start, end).templateStatSeq()(1))

      val scanner = new Scanners.Scanner(source, start, if whole then -1 else end)
      val tokens = List.newBuilder[(Int, Int, Int)]

      while scanner.token != Tokens.EOF do
        val token = scanner.token
        val offset = scanner.offset
        scanner.nextToken()
        tokens += ((offset, scanner.lastOffset, token))

      // The scanner reports what the parser reported already, once for each of them.
      val diagnostics = reporter.removeBufferedMessages.distinctBy: diagnostic =>
        (diagnostic.pos.start, diagnostic.message)

      // The compiler remembers, in a context's base, each source a position has been asked
      // for in, with the whole of its text, and forgets them when a run begins there. No run
      // begins in the parser's base, so it is told to forget here, as a run would tell it:
      // what it then holds is no more than the texts whose positions have been read since.
      // Nothing a `Parsed` holds is lost by it: an untyped tree has no types, and a source's
      // entry is made again when a position is next asked for in it.
      base.base.reset()

      new Parsed(source, tree, tokens.result().toArray, diagnostics, context)

  // Types `text` as the source `name`. `replace` is given the tree the parser made, and
  // answers the tree to type in its place: a part which does not compile can be replaced by
  // something of a known type, and the rest typed as if it did. `null` types the tree as it
  // was parsed. Unless the run finished, nothing of it is kept, and the source's tree is what
  // it was.
  def typecheck
    ( name: String, text: String, replace: ((untpd.Tree, Context) => untpd.Tree) | Null )
  :   Outcome =

    pending = true

    try
      on: () =>
        if abandoned then dtdn.InteractiveDriver.Outcome.Cancelled else
          replacement.function = replace

          try driver.compile(uri(name), text)
          finally replacement.function = null

    finally
      pending = false
      abandoned = false

  // Types `tree`, which is not typed, as it would be typed at `offset` in the source `name`:
  // in the context which the typed tree of that source gives there, with what is in scope
  // there, against `expected`, or against no type if that is `null`. Nothing of the source is
  // typed again, and nothing is kept. It is `null` if no run has finished for the source.
  def typecheck(name: String, offset: Int, tree: untpd.Tree, expected: Type | Null)
  :   Typed | Null =

    on: () =>
      val unit = this.unit(name)

      if unit == null then null else
        val outer: Context = driver.currentCtx.fresh.setCompilationUnit(unit)
        val path = dtdn.Interactive.pathTo(unit.tpdTree, Spans.Span(offset))(using outer)
        val reporter = new StoreReporter(null) with UniqueMessagePositions

        val local: Context =
          dtdn.Interactive.contextOfPath(path)(using outer).fresh
          . setReporter(reporter)
          . setNewTyperState()

        val prototype: Type =
          if expected == null then dtd.core.Types.WildcardType else expected

        given Context = local
        val typed = local.typer.typed(tree, prototype)
        new Typed(typed, reporter.removeBufferedMessages, local)

  // Forgets the source `name` as it was last typed. If it is a file of the module, it is typed
  // again as it is on disk, so that what the other sources see of it is what was saved, and
  // not what was being written; the outcome is that run's, and `null` if there was none.
  def close(name: String): Outcome | Null =
    on: () =>
      driver.close(uri(name))
      val file = jnf.Paths.get(name).nn.toAbsolutePath.nn

      if !jnf.Files.isRegularFile(file) then null
      else driver.compile(uri(name), new String(jnf.Files.readAllBytes(file), "UTF-8"))

  // Stops the run in progress, or the one which has been asked for and has not begun. It may
  // be called from any thread, and answers whether there was one.
  def cancel(): Boolean =
    val engine = this.engine

    if !pending || engine == null then false else
      abandoned = true
      engine.cancel()
      true

  // What another thread may hold to stop a run.
  val canceller: Canceller = new Canceller(this)

  // Runs `function` on the session's thread, where the typed trees and their contexts are
  // good, and where the stack is deep enough to walk them.
  def ask[result](function: Interactive => result): result = on(() => function(this))

  // Runs `function` on the session's thread when the thread is next free, and does not wait
  // for it: after the run in progress, and whatever else was asked before. What it throws is
  // lost, so a function which can fail says so itself, with `tell`.
  def later(function: Interactive => Unit): Unit =
    tasks.put(new juc.FutureTask[Object](() => { function(this); null }))

  // Tells the tool something it did not ask: `message` is given to what the session was opened
  // with to hear it, on the calling thread, which may be any. A session which was opened with
  // nothing to hear it tells nobody.
  def tell(message: Array[Byte]): Unit =
    val listener = this.listener
    if listener != null then listener.accept(message)

  // Ends the session's thread. Nothing can be asked of the session afterwards.
  def shut(): Unit =
    live = false
    engine = null
    listener = null

  private def outcome(outcome: Outcome | Null): Object =
    def tagged(label: String, content: Array[Object]): Array[Object] =
      Array[Object](label, content)

    outcome match
      case null =>
        tagged("Closed", new Array[Object](0))

      case dtdn.InteractiveDriver.Outcome.Finished(diagnostics) =>
        tagged("Finished", Array[Object](notices(diagnostics, driver.currentCtx)))

      case dtdn.InteractiveDriver.Outcome.Cancelled =>
        tagged("Cancelled", new Array[Object](0))

      case dtdn.InteractiveDriver.Outcome.Failed(error) =>
        val message = error.getMessage
        tagged("Failed", Array[Object](if message == null then Universal.toString(error) else message))

  // A warning which has no place in a source is the compiler's count of the errors and the
  // warnings it has reported already, which it makes at the end of every run.
  private def notices(diagnostics: List[Diagnostic], context: Context): Array[Object] =
    diagnostics.filter: diagnostic =>
      diagnostic.level == dtd.interfaces.Diagnostic.ERROR || diagnostic.position.isPresent

    . map(Driver.noticed(_, name)(using context)).toArray[Object]

  def apply(request: Object | Null, signal: juf.Function[Object, Object] | Null): Object =
    request match
      case Array("Version", _) =>
        version

      case Array("Open", Array(arguments: Array[Object] @unchecked,
          sources: Array[Object] @unchecked, rest*)) =>

        val pickling = rest.contains(java.lang.Boolean.TRUE)

        val buffers = sources.toList.collect:
          case Array(name: String, Array(text: String)) => (name, text)

        val files = sources.toList.collect:
          case Array(name: String, Array()) => name

        val listener: juf.Consumer[Array[Byte]] | Null =
          if signal == null then null else message => { signal.apply(message); () }

        java.lang.Boolean.valueOf(open(arguments.toList.map(text(_)), buffers, files, listener, pickling)).nn

      case Array("Parse", Array(name: String, text: String)) =>
        val parsed = parse(name, text)
        notices(parsed.diagnostics, parsed.context)

      case Array("Type", Array(name: String, text: String)) =>
        val function: ((untpd.Tree, Context) => untpd.Tree) | Null = analysis match
          case analysis: Analysis => (tree, context) => analysis.replace(name, tree)(using context)
          case _                  => null

        // The outcome is encoded on the session's thread, where its context is good.
        pending = true

        try on(() => outcome(typecheck(name, text, function)))
        finally
          pending = false
          abandoned = false

      case Array("Close", Array(name: String)) =>
        on(() => outcome(close(name)))

      case Array("Cancel", _) =>
        java.lang.Boolean.valueOf(cancel()).nn

      case Array("Ask", Array(request: Array[Byte])) =>
        analysis match
          case analysis: Analysis => on(() => analysis.ask(this, request))
          case _ => throw IllegalStateException("anthology: the session has no analysis")

      // The analysis is handed the request on the caller's thread, and does not answer it.
      case Array("Post", Array(request: Array[Byte])) =>
        analysis match
          case analysis: Analysis => analysis.post(this, request)
          case _ => throw IllegalStateException("anthology: the session has no analysis")

        java.lang.Boolean.TRUE.nn

      case Array("Tasty", Array(name: String)) =>
        val pickled = tasty(name)

        if pickled == null then new Array[Object](0) else
          Array[Object](pickled.map((name, bytes) => Array[Object](name, bytes)).toArray[Object])

      case Array("Shut", _) =>
        shut()
        java.lang.Boolean.TRUE.nn

      case _ =>
        throw IllegalArgumentException("anthology: a request the interactive driver does not know")
