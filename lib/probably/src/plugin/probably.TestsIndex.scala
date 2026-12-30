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

import dotty.tools.dotc.*, ast.tpd, core.*, Constants.*, Contexts.*, Flags.*, Names.*, Symbols.*,
    Types.*

// The static index of Probably tests: what `META-INF/probably/tests/<source>` records for each
// source file, so that a host — the fume test runner — can enumerate a classpath's tests, and
// arrange them into their hierarchy, WITHOUT running any suite.
//
// Nothing here is inferred from where a declaration sits in the source. Every declaration
// (`test`, `suite`, sedentary's `bench`, …) takes a contextual `probably.Testable`, and the
// typed tree says exactly which one the compiler chose:
//
//  - the `testable` member of a `Suite`: the declaration is at the root of that suite, which
//    is known by its id — its `Topic`, if the id is given, and otherwise derived from its
//    title as `probably.Suite.derive` derives it;
//  - the parameter of a `suite(…)` block, which the indexer has already placed: the declaration
//    is in that group;
//  - a parameter of a method (`def cases()(using Testable of "json")`): the declaration is
//    wherever that method is called from, which the `call` lines record, and its `Topic`
//    still names the suite, by its id;
//  - the parameter of an `impromptu` block, whose `Topic` is `Impromptu`: the declaration is
//    left out, and an `open` line marks the place as having more tests than are listed.
//
// The lines are tab-separated, with `\\`, `\t`, `\n` escaped in every field, `\/` for a `/`
// within a path segment, and `\*` standing for a part of a name which is only known at
// runtime (a substitution in `m"…"`, or a name that is not a literal at all):
//
//     suite  <class>  <topic>  <title>  <line>
//     group  <topic>  <method>  <path>  <name>  <moniker>  <line>
//     test   <topic>  <method>  <path>  <kind>  <name>  <moniker>  <tags>  <line>  <spread>
//     nest   <topic>  <method>  <path>  <class of the suite invoked>  <line>
//     call   <topic>  <method>  <path>  <method called>  <line>
//     open   <topic>  <method>  <path>  <line>
//
// `<topic>` is the suite's id (empty if the method is generic in it), `<method>` is empty for a
// declaration placed from a suite's root and otherwise the method whose parameter it hangs
// from, and `<path>` is the `/`-separated NAMES of the groups between that root and the
// declaration (a group's moniker is on its own `group` line, and a suite's title, which is
// the name its tests' ids are computed from, on its `suite` line). `<tags>` are comma-separated,
// and `<spread>` is `spread` for a test declared over axes, whose cells only a run enumerates.
//
// A test's id is not recorded, because it follows from the names: see `probably.Test.Id#id`.
//
// Each file is headed by three lines: `# probably tests <version>`; `# source: <path>`, the
// source as the compiler was given it; and `# digest: <hex>`, the BLAKE3 digest of the source's
// text as UTF-8, in 64 lower-case hex digits, so that a tool which shows a test at its line
// knows which text the line is of. The third is what version 3 added to version 2.
//
// The same survey is there for a tool which has a typed tree of its own, a presentation
// compiler above all: `records` gives a source's suites, groups and tests as values, each with
// its extent in the source, and the lines above are those values written out.
object TestsIndex:
  val version: Int = 3

  // What stands in a name for a part which is only known at runtime: a substitution in
  // `m"…"`, or the whole of a name which is not a literal. It is written `\*` in a line.
  val hole: Char = '\u0000'

  // Where a declaration is in its source: the offsets of its first character and of the one
  // after its last, in the characters of the source's text, and the line of the first, counted
  // from 1. A test's is that of the application which declares it, `test(m"…")`, without its
  // body or its assertion; a group's is the whole `suite(m"…")` block, and a suite's the whole
  // class.
  final case class Extent(start: Int, end: Int, line: Int)

  // Where a declaration belongs: the id of its suite, if that is known where it is written;
  // the method whose `Testable` parameter it hangs from, if it is not placed from a suite's
  // root; and the names of the groups between that root, or that method, and the declaration.
  final case class Place(topic: Option[String], method: Option[String], path: List[String])

  // One thing a source declares. A suite, a group and a test each have their names from the
  // root — the suite's title, the groups' names and their own — and the six hex digits they
  // are known by (`probably.Test.Id#id`), where those follow from this source alone: where the
  // declaration is placed from the root of a suite which this source declares, and no name
  // among them has a hole. They are the names and the id of the suite run on its own: within
  // another suite which invokes it, both are headed by that suite's.
  enum Record:
    // A suite: the full name of its class, its id (given, or derived from its title) and its
    // title.
    case Suite
      ( name:   String,
        topic:  Option[String],
        title:  String,
        id:     Option[String],
        extent: Option[Extent] )

    // A `suite(…)` block.
    case Group
      ( place:   Place,
        name:    String,
        moniker: Option[String],
        names:   Option[List[String]],
        id:      Option[String],
        extent:  Option[Extent] )

    // A test, a benchmark, a stress test or a profile: `kind` is `check`, `bench`, `stress`
    // or `profile`, and `spread` says that it is declared over axes.
    case Test
      ( place:   Place,
        kind:    String,
        name:    String,
        moniker: Option[String],
        tags:    List[String],
        spread:  Boolean,
        names:   Option[List[String]],
        id:      Option[String],
        extent:  Option[Extent] )

    // A suite invoked from within another, by the full name of its class.
    case Nest(place: Place, suite: String, extent: Option[Extent])

    // A call of a method which takes a `Testable`, and so may declare tests where it is called.
    case Call(place: Place, method: String, extent: Option[Extent])

    // An `impromptu` block: a place with more tests than a source says.
    case Open(place: Place, extent: Option[Extent])

    def extent: Option[Extent]

    // The line of the index which records this.
    def line: String =
      def position: String = String.valueOf(extent.map(_.line).getOrElse(0)).nn

      def fields(place: Place): List[String] =
        List
          ( escape(place.topic.getOrElse("")),
            escape(place.method.getOrElse("")),
            place.path.map(segment).mkString("/") )

      val all: List[String] = this match
        case Suite(name, topic, title, _, _) =>
          List("suite", escape(name), escape(topic.getOrElse("")), escape(title), position)

        case Group(place, name, moniker, _, _, _) =>
          "group" :: fields(place) ::: List(escape(name), escape(moniker.getOrElse("")), position)

        case Test(place, kind, name, moniker, tags, spread, _, _, _) =>
          "test" :: fields(place) ::: List
            ( kind,
              escape(name),
              escape(moniker.getOrElse("")),
              escape(tags.mkString(",")),
              position,
              if spread then "spread" else "" )

        case Nest(place, suite, _) =>
          "nest" :: fields(place) ::: List(escape(suite), position)

        case Call(place, method, _) =>
          "call" :: fields(place) ::: List(escape(method), position)

        case Open(place, _) =>
          "open" :: fields(place) ::: List(position)

      all.mkString("\t")

  // `probably.Test.Id#id`: the low 24 bits, in hex, of the hash of a name with the sum of the
  // hashes of the names of everything it is within.
  private def identify(above: List[String], name: String): Option[String] =
    if (name :: above).exists(_.indexOf(hole) >= 0) then None else
      def hash(text: String): Int = scala.Universal.hashCode(text)
      val sum: Int = above.foldLeft(0) { (sum, name) => sum + hash(name) }
      Some(String.format("%06x", Int.box((sum ^ hash(name)) & 0xffffff)).nn)

  // `probably.Suite.derive`: the id of a suite which is declared by its title alone.
  private def derive(title: String): String =
    val builder = new StringBuilder

    title.toLowerCase.nn.foreach: char =>
      if Character.isLetterOrDigit(char) then builder.append(char)
      else if builder.nonEmpty && builder.last != '-' then builder.append('-')

    if builder.nonEmpty && builder.last == '-' then builder.setLength(builder.length - 1)
    if builder.isEmpty then "suite" else scala.Universal.toString(builder)

  // What an id may be, so that it can be typed on a command line unquoted: a tag's rule.
  private val Admissible = "[A-Za-z_][A-Za-z0-9_-]*".r

  private case class Frame
    ( topic: Option[String], impromptu: Boolean, method: Option[String], path: List[String] ):

    def child(segment: String): Frame = copy(path = path :+ segment)
    def place: Place = Place(topic, method, path)

  private def escape(text: String): String =
    val builder = new StringBuilder

    text.foreach:
      case '\\'   => builder.append("\\\\")
      case '\t'   => builder.append("\\t")
      case '\n'   => builder.append("\\n")
      case `hole` => builder.append("\\*")
      case char   => builder.append(char)

    scala.Universal.toString(builder)

  private def segment(text: String): String = escape(text).replace("/", "\\/").nn

  // The text of a `Message` as `fulminate.Message#text` gives it: escapes decoded and backticks
  // dropped as the `m` macro does, then each line trimmed and joined to the last with a space.
  private def decode(part: String): String =
    val builder = new StringBuilder
    var index = 0

    while index < part.length do
      part.charAt(index) match
        case '\\' if index + 1 < part.length =>
          part.charAt(index + 1) match
            case 'u' if index + 6 <= part.length =>
              // Four digits, each one `parseInt` reads, cannot fail to parse or overflow.
              val hex = part.substring(index + 2, index + 6).nn

              if hex.forall(Character.digit(_, 16) >= 0)
              then builder.append(Integer.parseInt(hex, 16).toChar)

              index += 6

            case char =>
              builder.append:
                char match
                  case 'n' => '\n'
                  case 'r' => '\r'
                  case 'f' => '\f'
                  case 'b' => '\b'
                  case 't' => '\t'
                  case 'e' => '\u001b'
                  case _   => char

              index += 2

        case '`' =>
          index += 1

        case char =>
          builder.append(char)
          index += 1

    scala.Universal.toString(builder)

  private def unwrap(text: String): String =
    val builder = new StringBuilder

    text.split("\n").nn.foreach: line =>
      val line2 = line.nn

      if line2.forall(_.isWhitespace) then builder.append("\n") else
        if builder.nonEmpty then builder.append(" ")

        builder.append
          ( line2.replaceAll("^ *", "").nn.replaceAll(" *$", "").nn.replaceAll("\\s+", " ").nn )

    scala.Universal.toString(builder)

  // The content of an interpolated string literal with the given prefix (`m"…"`, `m"""…"""`),
  // its substitutions replaced by holes; `None` if the source is anything else.
  private def literal(prefix: String, source: String): Option[String] =
    val body: Option[String] =
      if source.startsWith(prefix + "\"\"\"") && source.endsWith("\"\"\"") &&
        source.length >= prefix.length + 6
      then Some(source.substring(prefix.length + 3, source.length - 3).nn)
      else if source.startsWith(prefix + "\"") && source.endsWith("\"") &&
        source.length >= prefix.length + 2
      then Some(source.substring(prefix.length + 1, source.length - 1).nn)
      else None

    body.map: body =>
      val builder = new StringBuilder
      var index = 0

      while index < body.length do
        body.charAt(index) match
          case '$' if index + 1 < body.length && body.charAt(index + 1) == '$' =>
            builder.append('$')
            index += 2

          case '$' if index + 1 < body.length && body.charAt(index + 1) == '{' =>
            var depth = 1
            index += 2

            while index < body.length && depth > 0 do
              if body.charAt(index) == '{' then depth += 1
              else if body.charAt(index) == '}' then depth -= 1

              index += 1

            builder.append(hole)

          case '$' if index + 1 < body.length && body.charAt(index + 1).isUnicodeIdentifierStart =>
            index += 1
            while index < body.length && body.charAt(index).isUnicodeIdentifierPart do index += 1
            builder.append(hole)

          case '\\' if index + 1 < body.length =>
            builder.append('\\').append(body.charAt(index + 1))
            index += 2

          case char =>
            builder.append(char)
            index += 1

      scala.Universal.toString(builder)

  private val Identifier = "n\"([^\"]*)\"".r

  // Indexes one compilation unit, returning its lines, and reporting as errors a suite's id
  // which could not be typed on a command line, and a `Testable` with no topic: this is what
  // the plugin's phase calls.
  def index(unit: CompilationUnit, testable: Symbol, suite: Symbol)(using Context): List[String] =
    survey(unit, testable, suite, true).map(_.line)

  // What a typed compilation unit declares, in the order it is written: for a tool which has
  // a typed tree and is not the plugin, such as a presentation compiler with the text of an
  // editor. The rule is the plugin's own, and nothing is reported. There is nothing where
  // Probably is not on the compiler's classpath.
  def records(unit: CompilationUnit)(using Context): List[Record] =
    val suite = getClassIfDefined("probably.Suite")
    val testable = getClassIfDefined("probably.Testable")
    if !suite.exists || !testable.exists then Nil else survey(unit, testable, suite, false)

  private def survey(unit: CompilationUnit, testable: Symbol, suite: Symbol, strict: Boolean)
    ( using Context )
  :   List[Record] =

    val message: Symbol = getClassIfDefined("fulminate.Message")
    val codepoint: Symbol = getClassIfDefined("digression.Codepoint")
    val records: mutable.Buffer[Record] = mutable.Buffer()
    val frames: mutable.HashMap[Symbol, Frame] = mutable.HashMap()

    // The ids of the suite classes of this unit, given or derived.
    val suites: mutable.HashMap[Symbol, String] = mutable.HashMap()

    // The titles of the suites of this unit, by their ids.
    val titles: mutable.HashMap[String, String] = mutable.HashMap()
    val content: String = unit.source.textContent
    val topicName: TypeName = typeName("Topic")

    def source(tree: tpd.Tree): String =
      if tree.span.exists && tree.source == unit.source && tree.span.end <= content.length
      then content.substring(tree.span.start, tree.span.end).nn
      else ""

    def extent(tree: tpd.Tree): Option[Extent] =
      if !tree.span.exists || tree.source != unit.source then None else
        val line = unit.source.offsetToLine(tree.span.start) + 1
        Some(Extent(tree.span.start, tree.span.end, line))

    // The names above a declaration, from its suite's title, where they are known here.
    def above(frame: Frame): Option[List[String]] =
      if frame.method.nonEmpty then None
      else frame.topic.flatMap(titles.get).map(_ :: frame.path)

    def optional(text: String): Option[String] = if text.isEmpty then None else Some(text)

    def strip(tree: tpd.Tree): tpd.Tree = tree match
      case tpd.Inlined(_, Nil, expansion) => strip(expansion)
      case tpd.Typed(expression, _)       => strip(expression)
      case tpd.NamedArg(_, argument)      => strip(argument)
      case tpd.Block(Nil, expression)     => strip(expression)
      case _                              => tree

    // The values of the local `val`s seen so far. An application with named or defaulted
    // arguments is typed as a block which first binds its earlier arguments to `val`s, so the
    // name of `bench(m"…")(target = …)` reaches the method as a reference to one of them.
    val bound: mutable.HashMap[Symbol, tpd.Tree] = mutable.HashMap()

    def bind(statements: List[tpd.Tree]): Unit = statements.foreach:
      case definition: tpd.ValDef if !definition.symbol.is(Mutable) && !definition.rhs.isEmpty =>
        bound(definition.symbol) = definition.rhs

      case _ =>
        ()

    def written(tree: tpd.Tree): tpd.Tree = strip(tree) match
      case identifier: tpd.Ident => bound.get(identifier.symbol).map(written).getOrElse(tree)
      case _                     => tree

    // The topic a `Testable`'s type gives it: a suite's literal name, or `Impromptu`.
    def topicOf(tpe: Type): (Option[String], Boolean) =
      val member = tpe.widen.member(topicName)

      if !member.exists then (None, false) else member.info match
        case TypeAlias(alias) =>
          val symbol = alias.typeSymbol

          if symbol.exists && scala.Universal.toString(symbol.name) == "Impromptu" &&
            scala.Universal.toString(symbol.fullName).startsWith("probably.")
          then (None, true)
          else alias.dealias match
            case ConstantType(Constant(name: String)) => (Some(name), false)
            case _                                    => (None, false)

        case _ =>
          (None, false)

    def path(symbol: Symbol): String =
      val name = scala.Universal.toString(symbol.fullName).replace("$.", ".").nn
      if name.endsWith("$") then name.dropRight(1) else name

    def enclosingMethod(symbol: Symbol): Symbol =
      var owner = symbol
      while owner.exists && (!owner.is(Method) || owner.isAnonymousFunction) do owner = owner.owner
      owner

    // Where the declarations made with this contextual `Testable` belong.
    def resolve(argument: tpd.Tree): Frame =
      val symbol = strip(argument).symbol

      frames.getOrElse
        ( symbol,
          {
            val (topic, impromptu) = topicOf(argument.tpe)

            // A suite's own `Testable`: with a derived id, the topic does not say which suite,
            // but the member is selected from one: from `this` in a class, as a selection, and
            // in an object as an identifier whose type has the object for its prefix.
            def owner: Option[String] = strip(argument) match
              case tpd.Select(qualifier, _) =>
                suites.get(qualifier.tpe.widen.classSymbol)

              case identifier: tpd.Ident =>
                identifier.tpe match
                  case reference: TermRef => suites.get(reference.prefix.widen.classSymbol)
                  case _                  => None

              case _ =>
                None

            if symbol.exists && symbol.maybeOwner == suite &&
              scala.Universal.toString(symbol.name) == "testable"
            then Frame(topic.orElse(owner), impromptu, None, Nil)
            else if symbol.exists && symbol.is(Param) && enclosingMethod(symbol).exists
            then Frame(topic, impromptu, Some(path(enclosingMethod(symbol))), Nil)
            else if symbol.exists then Frame(topic, impromptu, Some(path(symbol)), Nil)
            else Frame(topic, impromptu, Some("?"), Nil)
          } )

    def unroll(tree: tpd.Tree): (tpd.Tree, List[List[tpd.Tree]]) = tree match
      case tpd.Apply(function, arguments) =>
        val (core, lists) = unroll(function)
        (core, lists :+ arguments)

      case tpd.TypeApply(function, _) =>
        unroll(function)

      case _ =>
        (tree, Nil)

    def pair(method: Symbol, lists: List[List[tpd.Tree]]): List[(Symbol, tpd.Tree)] =
      val parameters = method.paramSymss.filter: list => list.isEmpty || list.head.isTerm
      parameters.zip(lists).flatMap: (parameters, arguments) => parameters.zip(arguments)

    // The parameters and arguments of an application and of whatever it is selected from, so
    // that `bench(m"…", n"slow")(target = …).over(axis)(…)` yields its name and tags.
    def pairs(tree: tpd.Tree): List[(Symbol, tpd.Tree)] = strip(tree) match
      case tpd.Block(statements, expression) =>
        bind(statements)
        pairs(expression)

      case tree: (tpd.Apply | tpd.TypeApply) if tree.symbol.exists =>
        val (core, lists) = unroll(tree)

        pair(tree.symbol, lists) ++ (core match
          case tpd.Select(qualifier, _) => pairs(qualifier)
          case _                        => Nil)

      case _ =>
        Nil

    def isTestable(tpe: Type): Boolean = tpe.widen.derivesFrom(testable)

    def named(tpe: Type, name: String): Boolean =
      val symbol = tpe.typeSymbol
      symbol.exists && scala.Universal.toString(symbol.name) == name

    def nameOf(pairs: List[(Symbol, tpd.Tree)]): String =
      pairs.collectFirst:
        case (parameter, argument) if message.exists && parameter.info.derivesFrom(message) =>
          literal("m", source(written(argument))).map { text => unwrap(decode(text)) }
          . getOrElse(String.valueOf(hole).nn)

      . getOrElse(String.valueOf(hole).nn)

    def monikerOf(pairs: List[(Symbol, tpd.Tree)]): String =
      pairs.collectFirst:
        case (parameter, argument)
          if named(parameter.info, "Name") &&
            parameter.info.argInfos.headOption.exists(named(_, "Probing")) =>

          Identifier.findFirstMatchIn(source(written(argument))).map(_.group(1).nn).getOrElse("")

      . getOrElse("")

    def tagsOf(pairs: List[(Symbol, tpd.Tree)]): List[String] =
      pairs.collectFirst:
        case (parameter, argument)
          if parameter.info.isRepeatedParam &&
            parameter.info.argInfos.headOption.exists(named(_, "Tag")) =>

          Identifier.findAllMatchIn(source(written(argument))).map(_.group(1).nn).toList

      . getOrElse(Nil)

    def kindOf(method: Symbol): String =
      val owner = scala.Universal.toString(method.owner.fullName)

      if owner.startsWith("sedentary.Bench") then "bench"
      else if owner.startsWith("sedentary.Stress") then "stress"
      else if owner.startsWith("sedentary.Profile") then "profile"
      else "check"

    // The contextual `Testable` parameters of a block passed as an argument.
    def blockParameters(argument: tpd.Tree): List[Symbol] = strip(argument) match
      case tpd.Block((definition: tpd.DefDef) :: Nil, _: tpd.Closure) =>
        definition.termParamss.flatten.map(_.symbol).filter: symbol => isTestable(symbol.info)

      case _ =>
        Nil

    val traverser = new tpd.TreeTraverser:
      // The frame of the enclosing suite, block or method, for what takes no `Testable`.
      private var lexical: Option[Frame] = None

      // Whether the declaration being visited is the receiver of `over`.
      private var spread: Boolean = false

      private def within(frame: Option[Frame])(action: => Unit): Unit =
        val saved = lexical
        lexical = frame
        try action finally lexical = saved

      def traverse(tree: tpd.Tree)(using Context): Unit = tree match
        case tree: tpd.TypeDef
          if tree.symbol.isClass && tree.symbol != suite && tree.symbol.derivesFrom(suite) =>

          val (stated, _) = topicOf(tree.symbol.thisType)

          // The title is the `Message` passed to `Suite`'s constructor.
          val title: String = tree.rhs match
            case template: tpd.Template =>
              template.parents.collectFirst:
                case parent: tpd.Apply if parent.symbol.maybeOwner == suite => nameOf(pairs(parent))

              . getOrElse(String.valueOf(hole).nn)

            case _ =>
              String.valueOf(hole).nn

          stated.foreach: id =>
            if strict && !Admissible.matches(id) then
              report.error
                ( s"the suite id \"$id\" must be a letter or `_` followed by letters, digits, " +
                  "`_` or `-`, so that it can be typed on a command line",
                  tree.srcPos )

          val topic: Option[String] =
            stated.orElse(if title.contains(hole) then None else Some(derive(title)))

          topic.foreach: id =>
            suites(tree.symbol) = id
            titles(id) = title

          if tree.symbol.is(Module) && tree.symbol.isStatic then
            records +=
              Record.Suite(path(tree.symbol), topic, title, identify(Nil, title), extent(tree))

          within(Some(Frame(topic, false, None, Nil)))(traverseChildren(tree))

        case tree: tpd.DefDef if !tree.symbol.isAnonymousFunction =>
          val parameter =
            tree.termParamss.flatten.map(_.symbol).find: symbol =>
              symbol.is(Given) && isTestable(symbol.info)

          parameter match
            case Some(parameter) =>
              // A `Testable` with no topic satisfies no declaration, so one written in this
              // method would silently take whichever `Testable` the enclosing scope has.
              if strict && !parameter.info.widen.member(topicName).info.isInstanceOf[TypeAlias]
              then
                report.error
                  ( "this Testable has no topic, so a test declared in this method would not be " +
                    "declared for it: write `Testable of \"<the suite's name>\"`, or " +
                    "`Testable of topic` for a type parameter `topic <: Label`",
                    parameter.srcPos )

              val (topic, impromptu) = topicOf(parameter.info)

              within(Some(Frame(topic, impromptu, Some(path(tree.symbol)), Nil))):
                traverseChildren(tree)

            case None =>
              traverseChildren(tree)

        case tree: tpd.Apply =>
          application(tree)

        case tree: tpd.Block =>
          bind(tree.stats)
          traverseChildren(tree)

        case _ =>
          traverseChildren(tree)

      private def application(tree: tpd.Apply)(using Context): Unit =
        val method = tree.symbol
        val (core, lists) = unroll(tree)
        val paired = if method.exists && method.is(Method) then pair(method, lists) else Nil

        val context: Option[Frame] =
          paired.collectFirst:
            case (parameter, argument) if parameter.is(Given) && isTestable(argument.tpe) =>
              resolve(argument)

        val block: Option[tpd.Tree] =
          paired.collectFirst:
            case (parameter, argument)
              if defn.isContextFunctionType(parameter.info) &&
                parameter.info.dealias.argInfos.headOption.exists(isTestable) =>

              argument

        val declares: Boolean =
          codepoint.exists && paired.exists: (parameter, _) =>
            parameter.is(Given) && parameter.info.derivesFrom(codepoint)

        // A block's frame is registered for its parameters before anything inside is visited.
        var inner: Option[Frame] = None

        (context, block) match
          case (Some(frame), Some(block)) =>
            val parameters = blockParameters(block)
            val impromptu = parameters.exists: symbol => topicOf(symbol.info)(1)

            val frame2: Frame =
              if impromptu then
                if !frame.impromptu then records += Record.Open(frame.place, extent(tree))
                frame.copy(impromptu = true)
              else
                val name = nameOf(paired)
                val outer = above(frame)

                if !frame.impromptu then
                  records +=
                    Record.Group
                      ( frame.place,
                        name,
                        optional(monikerOf(paired)),
                        outer.map(_ :+ name),
                        outer.flatMap(identify(_, name)),
                        extent(tree) )

                frame.child(name)

            parameters.foreach: symbol => frames(symbol) = frame2
            inner = Some(frame2)

          case (Some(frame), None) if !frame.impromptu =>
            if declares then
              val all = paired ++ (core match
                case tpd.Select(qualifier, _) => pairs(qualifier)
                case _                        => Nil)

              val axial = spread || scala.Universal.toString(method.name) == "over"
              spread = false
              val name = nameOf(all)
              val outer = above(frame)

              records +=
                Record.Test
                  ( frame.place,
                    kindOf(method),
                    name,
                    optional(monikerOf(all)),
                    tagsOf(all),
                    axial,
                    outer.map(_ :+ name),
                    outer.flatMap(identify(_, name)),
                    extent(tree) )
            else if !scala.Universal.toString(method.name).contains("$default$") then
              records += Record.Call(frame.place, path(method), extent(tree))

          case _ =>
            if method.exists && scala.Universal.toString(method.name) == "apply" &&
              method.maybeOwner == suite
            then
              core match
                case tpd.Select(qualifier, _) =>
                  val invoked: String = path(qualifier.tpe.widen.classSymbol)

                  lexical.filter(!_.impromptu).foreach: frame =>
                    records += Record.Nest(frame.place, invoked, extent(tree))

                case _ =>
                  ()

        core match
          case tpd.Select(qualifier, _) =>
            val saved = spread

            spread =
              context.isEmpty && method.exists && scala.Universal.toString(method.name) == "over"

            try traverse(qualifier) finally spread = saved

          case _ =>
            ()

        spread = false

        lists.flatten.foreach: argument =>
          if block.exists(scala.Universal.eq(_, argument)) then within(inner)(traverse(argument))
          else traverse(argument)

    traverser.traverse(unit.tpdTree)
    records.toList
