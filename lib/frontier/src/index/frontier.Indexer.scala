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
package frontier

import java.io.File
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, StandardCopyOption}
import java.security.MessageDigest
import java.util.concurrent.ConcurrentHashMap
import java.util.zip.ZipFile

import scala.collection.mutable

import dotty.tools.dotc.*, core.*, Contexts.*, Flags.*, NameOps.*, Names.*, StdNames.*, Symbols.*,
    Types.*

// The givens of a classpath: every public `given`, and every implicit value, which can be
// reached through packages and objects alone, and so imported. It is read from the classpath
// as it stands, after compilation, by the compiler's own loader: the TASTy of each jar and each
// directory of classes is completed as far as its members' signatures, in a compiler context
// of its own, and nothing is written while anything is compiled.
//
// A given is recorded under every class its type is an instance of, so it is found by any of
// them, and with the class its `Self` member is an alias of, where it has one, so that a
// search for `Text is Showable` need not be shown the instance for every other type. A given
// which an object inherits from a trait is recorded as the object's own, since that is how it
// is imported.
//
// The index of each entry of a classpath is kept in a file in the user's cache directory,
// named from the entry's path and the compiler's version, and headed by a fingerprint of the
// entry: a jar's size and time, or those of every `.tasty` file in a directory. So a release's
// jars are indexed once on a machine, and a module's classes again only when they change. The
// files are private to this object, and may change with it.
//
// This is the engine, written against the compiler and the JDK alone: `Givens`, in the
// component above, is what a tool is given.
private[frontier] object Indexer:
  // A given, by the two paths it is known by. To find it again in a compiler, the object or
  // package it is a member of, each name of the path encoded so that none contains a `.`, and
  // its own name, encoded too. To show it, the path it is imported from, which is that of its
  // owner without the objects which stand for a source file's top level, and its name, both as
  // they are written. Then the class of its `Self`, if it has one and it is a class, and the
  // classes it is an instance of, each by the path it is written with.
  final class Entry
    ( val owner: String,
      val name:  String,
      val scope: String,
      val label: String,
      val self:  String,
      val keys:  List[String] )

  final class Index(val entries: List[Entry]):
    private val byKey: Map[String, List[Entry]] =
      val collected: mutable.LinkedHashMap[String, mutable.ListBuffer[Entry]] =
        mutable.LinkedHashMap()

      entries.foreach: entry =>
        entry.keys.foreach: key =>
          collected.getOrElseUpdate(key, mutable.ListBuffer()) += entry

      collected.view.mapValues(_.toList).toMap

    def size: Int = entries.length

    // The givens which are instances of a class, and are for a `Self` of another class, if one
    // is named. A given whose `Self` is no class, a type parameter above all, is for any.
    def apply(key: String, self: String): List[Entry] =
      byKey.getOrElse(key, Nil).filter: entry =>
        self.isEmpty || entry.self.isEmpty || entry.self == self

  private val format: String = "frontier givens 2"

  // What has been read or made in this JVM, by the path of the classpath entry, with the
  // fingerprint it had.
  private val loaded: ConcurrentHashMap[String, (String, List[Entry])] = ConcurrentHashMap()

  // An entry is indexed for as long as this, and what remains is left for the next search.
  private val patience: Long = 20_000_000_000L

  // A cache file which nothing has read for this long is deleted when another is written.
  private val retention: Long = 45L*24*60*60*1000

  // The index of a classpath, as the compiler is given it: read from the cache where an entry
  // is as it was, and made, and kept, where it is not.
  def index(classpath: String): Index =
    val roots: List[String] =
      classpath.split(File.pathSeparator).nn.toList.map(_.nn).filter(_.nonEmpty).distinct

    val located: List[(String, String)] = roots.flatMap: root =>
      try fingerprint(File(root)).map(root -> _).toList
      catch case error: Throwable if survivable(error) => Nil

    val pending: List[(String, String)] = located.filter: (root, print) =>
      recall(root, print).isEmpty

    if pending.nonEmpty then
      try make(classpath, pending)
      catch case error: Throwable if survivable(error) => ()

    Index(located.flatMap { (root, print) => recall(root, print).getOrElse(Nil) })

  // The path of a class, an object or a package from the root: its owners' names and its own,
  // each encoded, with a `.` between.
  def locus(symbol: Symbol)(using Context): String =
    def recur(symbol: Symbol, done: List[String]): List[String] =
      if !symbol.exists || symbol == defn.RootClass || symbol.isEffectiveRoot then done
      else
        val name = scala.Universal.toString(symbol.name.stripModuleClassSuffix.encode)
        recur(symbol.owner, name :: done)

    recur(symbol, Nil).mkString(".")

  // The path a class, an object or a package is written with: its owners' names and its own,
  // as they are in source, without the objects which stand for the top level of a source file,
  // whose members are written as the package's.
  def title(symbol: Symbol)(using Context): String =
    def recur(symbol: Symbol, done: List[String]): List[String] =
      if !symbol.exists || symbol == defn.RootClass || symbol.isEffectiveRoot then done
      else if symbol.isPackageObject then recur(symbol.owner, done)
      else
        val name = scala.Universal.toString(symbol.name.stripModuleClassSuffix.decode)
        recur(symbol.owner, name :: done)

    recur(symbol, Nil).mkString(".")

  // The class a type is, through its aliases, if it is one: an opaque type is its own, and a
  // type parameter, an abstract type, a union and a singleton are none.
  def head(tpe: Type)(using Context): Symbol = tpe.dealias match
    case reference: TypeRef =>
      val symbol = reference.symbol
      if symbol.isClass || symbol.is(Opaque) then symbol else NoSymbol

    case applied: AppliedType     => head(applied.tycon)
    case annotated: AnnotatedType => head(annotated.parent)
    case refined: RefinedType     => head(refined.parent)
    case _                        => NoSymbol

  // The class which a type's `Self` member is an alias of, as a path, or the empty text: for
  // a type with no such member, for a `Self` which is no class, and for one which is a class
  // every type is an instance of, as a type which was not inferred is taken to be.
  def self(tpe: Type)(using Context): String =
    tpe.member(tpnme.Self).info match
      case TypeAlias(alias) =>
        val symbol = head(alias)

        if !symbol.exists || symbol == defn.AnyClass || symbol == defn.ObjectClass
            || symbol == defn.AnyValClass || symbol == defn.MatchableClass
            || symbol == defn.NothingClass
        then ""
        else title(symbol)

      case _ =>
        ""

  // A definition an entry names: the reference by which it is a member of its object, and
  // whether the object inherits it, so that its own path is not the one to import it by.
  final class Found(val symbol: Symbol, val reference: TermRef, val inherited: Boolean)

  // The definitions an entry names, in a context which may not be the one it was found in.
  def resolve(entry: Entry)(using Context): List[Found] =
    val owner: Symbol =
      entry.owner.split('.').toList.foldLeft(defn.RootClass: Symbol): (scope, part) =>
        if !scope.exists then NoSymbol
        else
          val alternatives = scope.info.member(termName(part)).alternatives.map(_.symbol)

          alternatives.find { symbol => symbol.is(Package) || symbol.is(Module) } match
            case Some(found) => found.moduleClass
            case None        => NoSymbol

    if !owner.exists || !owner.is(ModuleClass) then Nil
    else
      val prefix: TermRef = owner.sourceModule.termRef

      prefix.member(termName(entry.name)).alternatives.map(_.symbol).filter(contextual).flatMap:
        symbol => prefix.select(symbol) match
          case reference: TermRef => List(Found(symbol, reference, symbol.owner != owner))
          case _                  => Nil

  // The givens which a compiler's classpath has for a type: the instances of its class which
  // are for its `Self`, if it has one, as the definitions they are in that compiler.
  def lookup(tpe: Type)(using Context): List[Found] = matching(of, tpe).flatMap(resolve)

  // The entries of an index which are for a type, as a compiler has it: the instances of its
  // class which are for its `Self`, if it has one.
  def matching(index: Index, tpe: Type)(using Context): List[Entry] =
    val typeclass = tpe.dealias.classSymbol
    if !typeclass.exists then Nil else index(title(typeclass), self(tpe))

  // The index of the classpath a compiler was given, which is made or read once for each of
  // its runs.
  def of(using Context): Index =
    val classpath = ctx.settings.classpath.value
    val run: AnyRef | Null = ctx.run

    if run == null then index(classpath)
    else
      scala.Universal.synchronized(runs):
        val known = runs.get(run)

        if known != null then known
        else
          val made = index(classpath)
          runs.put(run, made)
          made

  private val runs: java.util.WeakHashMap[AnyRef, Index] = java.util.WeakHashMap()

  private def contextual(symbol: Symbol)(using Context): Boolean =
    symbol.isTerm && (symbol.is(Given) || symbol.is(Implicit))

  private def visible(symbol: Symbol)(using Context): Boolean =
    !symbol.is(Private) && !symbol.is(Protected) && !symbol.privateWithin.exists

  // A method with a parameter which is not contextual is a conversion, and no instance.
  private def instance(tpe: Type)(using Context): Boolean = tpe match
    case poly: PolyType     => instance(poly.resType)
    case method: MethodType => method.isImplicitMethod && instance(method.resType)
    case _                  => true

  private def survivable(error: Throwable): Boolean = error match
    case _: VirtualMachineError  => false
    case _: InterruptedException => false
    case _                       => true

  // ---------------------------------------------------------------------------- the making

  private def make(classpath: String, pending: List[(String, String)]): Unit =
    val base = new ContextBase
    val initial = base.initialCtx.fresh
    initial.setSetting(initial.settings.classpath, classpath)
    initial.setSetting(initial.settings.color, "never")
    base.initialize()(using initial)

    given Context = initial
    val deadline: Long = System.nanoTime + patience

    val trivial: Set[Symbol] =
      Set
        ( defn.ObjectClass,
          defn.AnyClass,
          defn.AnyValClass,
          defn.MatchableClass,
          defn.ProductClass,
          defn.SerializableClass,
          getClassIfDefined("scala.Equals") )

    pending.foreach: (root, print) =>
      if System.nanoTime < deadline then
        val entries = mutable.ListBuffer[Entry]()
        val seen = mutable.HashSet[Symbol]()

        def record(path: String, scope: String, member: TermRef): Unit =
          val symbol = member.symbol
          val info = member.widen

          if contextual(symbol) && visible(symbol) && instance(info) then
            val result = info.finalResultType

            val keys: List[String] = result.baseClasses.collect:
              case base if !trivial(base) && !base.is(ModuleClass) && !base.is(Given) => title(base)

            val name = scala.Universal.toString(symbol.name.encode)
            val label = scala.Universal.toString(symbol.name.decode)
            val entry = Entry(path, name, scope, label, self(result), keys.distinct)
            if keys.nonEmpty && sound(entry) then entries += entry

        def walk(module: Symbol): Unit =
          if module.exists && module.is(Module) && visible(module) && seen.add(module) then
            val path = locus(module.moduleClass)
            val scope = title(module.moduleClass)

            module.termRef.implicitMembers.foreach: member =>
              try record(path, scope, member)
              catch case error: Throwable if survivable(error) => ()

            module.moduleClass.info.decls.toList.foreach: declaration =>
              if declaration.is(Module) && declaration.isTerm then
                try walk(declaration)
                catch case error: Throwable if survivable(error) => ()

        toplevels(File(root)).foreach: name =>
          try walk(getModuleIfDefined(name))
          catch case error: Throwable if survivable(error) => ()

        val found = entries.toList
        loaded.put(root, (print, found))
        store(root, print, found)

    prune()

  // A text which would not be read back as it is written is not written.
  private def sound(entry: Entry): Boolean =
    val texts = entry.owner :: entry.name :: entry.scope :: entry.label :: entry.self :: entry.keys

    texts.forall: text =>
      text.indexOf('\t') < 0 && text.indexOf('\n') < 0 && text.indexOf('\r') < 0

  // The top-level classes and objects of a jar or a directory, by the names of its `.tasty`
  // files, which are theirs: `gossamer/Bidi.tasty` is `gossamer.Bidi`, the class and its
  // object, or either.
  private def toplevels(root: File): List[String] =
    tasty(root).map: (path, _, _) =>
      path.substring(0, path.length - 6).nn.replace('/', '.').nn

  // The `.tasty` files of a jar or a directory, each with its size and its time.
  private def tasty(root: File): List[(String, Long, Long)] =
    if root.isDirectory then
      val found = mutable.ListBuffer[(String, Long, Long)]()

      def descend(directory: File, prefix: String): Unit =
        val children = directory.listFiles

        if children != null then
          children.foreach: child =>
            val name = child.nn.getName

            if child.nn.isDirectory then descend(child.nn, prefix + name + "/")
            else if name.nn.endsWith(".tasty")
            then found += ((prefix + name, child.nn.length, child.nn.lastModified))

      descend(root, "")
      found.toList.sortBy(_(0))
    else if root.isFile then
      val zip = ZipFile(root)

      try
        val found = mutable.ListBuffer[(String, Long, Long)]()
        val entries = zip.entries

        while entries.nn.hasMoreElements do
          val entry = entries.nn.nextElement.nn
          val name = entry.getName.nn
          if name.endsWith(".tasty") then found += ((name, entry.getSize, entry.getTime))

        found.toList
      finally zip.close()
    else Nil

  // What an entry of the classpath is known by: a jar by its size and its time, and a
  // directory by those of the `.tasty` files in it. One with no such file has no index.
  private def fingerprint(root: File): Option[String] =
    if root.isFile then Some("jar " + root.length + " " + root.lastModified)
    else if root.isDirectory then
      val files = tasty(root)

      if files.isEmpty then None else
        val digest = MessageDigest.getInstance("SHA-256")

        files.foreach: (path, size, time) =>
          digest.nn.update((path + "\t" + size + "\t" + time + "\n").getBytes(StandardCharsets.UTF_8))

        Some("directory " + hex(digest.nn.digest().nn))
    else None

  private def hex(bytes: Array[Byte]): String =
    val builder = new StringBuilder
    bytes.foreach { byte => builder.append(String.format("%02x", Byte.box(byte))) }
    scala.Universal.toString(builder)

  // ---------------------------------------------------------------------------- the keeping

  private def version: String = config.Properties.simpleVersionString

  // The directory the indexes are kept in: `soundness/givens` in the user's cache directory.
  private def directory: Option[File] =
    val base: Option[File] = Option(System.getenv("XDG_CACHE_HOME")).filter(_.nonEmpty) match
      case Some(cache) => Some(File(cache))
      case None        => Option(System.getProperty("user.home")).map(File(_, ".cache"))

    base.map { cache => File(File(cache, "soundness"), "givens") }

  private def file(root: String): Option[File] =
    directory.map: directory =>
      val digest = MessageDigest.getInstance("SHA-256")
      val path = File(root).getAbsolutePath
      val bytes = (version + "\n" + path).getBytes(StandardCharsets.UTF_8)
      File(directory, hex(digest.nn.digest(bytes).nn))

  // The index of an entry which has the fingerprint given, if it is known: from this JVM's
  // memory, or from its file.
  private def recall(root: String, print: String): Option[List[Entry]] =
    val known = loaded.get(root)

    if known != null && known(0) == print then Some(known(1))
    else
      val read: Option[List[Entry]] =
        try file(root).filter(_.isFile).flatMap(parse(_, print))
        catch case error: Throwable if survivable(error) => None

      read.foreach { entries => loaded.put(root, (print, entries)) }
      read

  private def parse(file: File, print: String): Option[List[Entry]] =
    val lines = Files.readAllLines(file.toPath, StandardCharsets.UTF_8)

    if lines.nn.isEmpty || lines.nn.get(0) != format + "\t" + print then None else
      val now = System.currentTimeMillis
      if now - file.lastModified > 24L*60*60*1000 then file.setLastModified(now): @annotation.nowarn
      val entries = mutable.ListBuffer[Entry]()
      var index = 1

      while index < lines.nn.size do
        val line = lines.nn.get(index).nn

        if !line.isEmpty && !line.startsWith("#") then
          val fields = line.split("\t", -1).nn.toList.map(_.nn)
          if fields.length >= 6 then
            entries +=
              Entry(fields(0), fields(1), fields(2), fields(3), fields(4), fields.drop(5))

        index += 1

      Some(entries.toList)

  // Written beside its target and moved into place, so that a reader finds the whole of one
  // index or of another; and two writers of one entry write the same.
  private def store(root: String, print: String, entries: List[Entry]): Unit =
    try
      file(root).foreach: target =>
        val parent = target.getParentFile.nn
        if !parent.isDirectory then parent.mkdirs(): @annotation.nowarn
        val builder = new StringBuilder
        builder.append(format).append('\t').append(print).append('\n')
        builder.append("# ").append(File(root).getAbsolutePath).append('\n')

        entries.foreach: entry =>
          builder.append(entry.owner).append('\t').append(entry.name).append('\t')
          builder.append(entry.scope).append('\t').append(entry.label).append('\t')
          builder.append(entry.self)
          entry.keys.foreach { key => builder.append('\t').append(key) }
          builder.append('\n')

        val unique = "" + ProcessHandle.current.nn.pid + "." + System.nanoTime
        val partial = File(parent, target.getName.nn + "." + unique + ".part")

        try
          val bytes = scala.Universal.toString(builder).getBytes(StandardCharsets.UTF_8)
          Files.write(partial.toPath, bytes)

          Files.move
            ( partial.toPath,
              target.toPath,
              StandardCopyOption.REPLACE_EXISTING,
              StandardCopyOption.ATOMIC_MOVE )

          ()
        finally if partial.exists then partial.delete(): @annotation.nowarn
    catch case error: Throwable if survivable(error) => ()

  // The files which nothing has read in a long time are those of entries which are no more:
  // the classes of a worktree since deleted, or a jar since replaced.
  private def prune(): Unit =
    try
      directory.foreach: directory =>
        val files = directory.listFiles
        val limit = System.currentTimeMillis - retention

        if files != null then
          files.foreach: file =>
            if file.nn.isFile && file.nn.lastModified < limit
            then file.nn.delete(): @annotation.nowarn
    catch case error: Throwable if survivable(error) => ()
