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

import java.util as ju
import java.util.concurrent as juc

import scala.jdk.CollectionConverters.*

import proscenium.dysasymptotics.linearSize
import proscenium.dysasymptotics.linearEdit // single edits are what these suites build their fixtures with

import soundness.*
import probably.Entry // not Galilei's, which `soundness.*` imports too

enum Codec:
  case Zip, Tar, Cpio

// A runner in LISTING mode over the given terms: `skip` records rather than runs, and
// nothing is ever reported, so a `Reporter[Unit]` suffices.
def listing(terms: List[Text] = Nil): Runner[Unit] =
  given reporter: Reporter[Unit] = new Reporter[Unit]:
    def report(): Unit = ()
    def fail(report: Unit, error: Throwable, active: Set[Test.Id]): Unit = ()
    def declare(report: Unit, suite: Testable): Unit = ()
    def complete(report: Unit): Unit = ()

  Runner(Selection.parse(terms).copy(listOnly = true))

// Outside any suite, where no `Testable` is in scope but the one a method is given.
object Orphans:
  def refused: proscenium.List[Boolean] =
    demilitarize:
      def orphan()(using Testable): Test.Id = test(m"orphan")
    . map(_.message.contains("a test must be declared for a Suite"))

object Tests extends Suite("testing", m"Probably Tests"):
  // The event sequence of a suite invoked with `terms`, as `label`s, with the exit status.
  def label(event: TestEvent): Text = event match
    case TestEvent.SuiteStarted(ref, _)             => t"suite-started:${ref.name}"
    case TestEvent.SuiteEnded(ref, _)               => t"suite-ended:${ref.name}"
    case TestEvent.TestScheduled(ref, _, _, _, _)   => t"scheduled:${ref.name}"
    case TestEvent.TestStarted(ref, _)              => t"started:${ref.name}"
    case TestEvent.TestEnded(ref, _)                => t"ended:${ref.name}"
    case TestEvent.TestCompleted(ref, _, _, outcome, _, _) => t"completed:${ref.name}:${outcome.outcome}"
    case TestEvent.RunCompleted(passed, _)          => if passed then "run-completed:true" else "run-completed:false"
    case TestEvent.RunTerminated(_, active, _)      => t"run-terminated:${active.map(_.name).join(",")}"
    case _                                          => "other"

  def invoked(suite: Suite[?], terms: Text): (Int, scala.List[Text]) =
    val events: juc.ConcurrentLinkedQueue[TestEvent] = juc.ConcurrentLinkedQueue()
    val exit = suite.invoke(terms, event => events.add(event))
    val labels = scala.collection.mutable.ListBuffer[Text]()
    events.forEach(event => labels.append(label(event.nn)))
    (exit, labels.toList)

  def index(labels: scala.List[Text], label: Text): Int = labels.indexOf(label)
  def verdicts(labels: scala.List[Text]): scala.collection.immutable.Set[Text] = labels.filter(_.starts("completed:")).toSet

  // The lines the compiler plugin recorded for one of this module's source files, in
  // `META-INF/probably/tests/<source>-<hash>`: read from wherever this class was loaded from,
  // a directory of classes or a jar.
  def indexed(source: Text): List[Text] =
    val location =
      java.io.File(runtimeClass(this).getProtectionDomain.nn.getCodeSource.nn.getLocation.nn.toURI)

    val directory = "META-INF/probably/tests/"
    def lines(bytes: scala.Array[Byte]): List[Text] = String(bytes, "UTF-8").cut("\n")

    if location.isDirectory then
      val files: List[java.io.File] =
        List.from(java.io.File(location, directory).listFiles.nn.iterator.map(_.nn))

      files.filter(value => Primitive.startsWith(value.getName.nn, source + "-")).flatMap: file =>
        lines(java.nio.file.Files.readAllBytes(file.toPath).nn)
    else
      val zip = java.util.zip.ZipFile(location)

      try
        val entries: List[java.util.zip.ZipEntry] =
          List.from(ju.Collections.list(zip.entries()).nn.asScala.iterator.map(_.nn))

        entries.filter(value => Primitive.startsWith(value.getName.nn, directory + source + "-")).flatMap: entry =>
          lines(zip.getInputStream(entry).nn.readAllBytes().nn)
      finally zip.close()

  // A suite as it might be in an editor: a test at its root, and a group with a test which
  // has a moniker and a tag.
  val specimen: Text =
    """|package specimen
        |
        |import soundness.*
        |import soundness.taggingNominative
        |
        |object Specimen extends Suite(m"Specimen tests"):
        |  def run(): Unit =
        |    test(m"at the root"):
        |      1 + 1
        |    . assert(_ == 2)
        |
        |    suite(m"Numbers"):
        |      test(m"in a group", n"grouped", n"slow"):
        |        2 + 2
        |      . assert(_ == 4)
        |""".stripMargin

  // What the index finds in a text which a compiler of its own has typed and has not
  // compiled, as a presentation compiler has the text of an editor: the errors of the typing,
  // and the records. The classpath is wherever this class was loaded from.
  def surveyed(code: Text): (List[Text], List[TestsIndex.Record]) =
    val location =
      java.io.File(runtimeClass(this).getProtectionDomain.nn.getCodeSource.nn.getLocation.nn.toURI)

    val options: scala.List[String] =
      scala.List
        ( "-classpath",
          location.getPath.nn,
          "-color:never",
          "-experimental",
          "-Zexplanation-givens",
          "-Zdiagnostic-givens" )

    val driver =
      dotty.tools.dotc.interactive.InteractiveDriver
        ( options, dotty.tools.dotc.interactive.CachedLogicalPackage.none )

    val uri = java.net.URI("file:///specimen/Specimen.scala")
    val diagnostics = driver.run(uri, code)
    given dotty.tools.dotc.core.Contexts.Context = driver.currentCtx

    val errors: scala.List[Text] =
      diagnostics.filter(_.level == dotty.tools.dotc.interfaces.Diagnostic.ERROR).map(_.message)

    (errors.to(List), TestsIndex.records(driver.compilationUnits(uri)).to(List))

  def run(): Unit =
    suite(m"The index of tests"):
      // `Probe`, in `probably.QueuedSuites.scala`, has tests at its root, in a group and in an
      // `aspirationally` block: its index lines, as the name paths and the ids they imply.
      def hashOf(text: Text): Int = Universal.hashCode(text)

      def path(line: Text): List[(Text, Text)] = line.cut("\t") match
        case "test" :: "probe" :: "" :: groups :: _ :: name :: _ =>
          val above: List[Text] = "probe" :: groups.cut("/").filter(_ != "")
          val hash: Int = above.fold(0) { (sum, name) => sum + hashOf(name) } ^ hashOf(name)

          List
            ( ( (above :+ name).join("/"),
                String.format("%06x", Int.box(hash & 0xffffff)).nn ) )

        case _ =>
          Nil

      def paths(): List[(Text, Text)] = indexed("probably.QueuedSuites.scala").flatMap(path)

      test(m"a suite's index agrees with a listing made by running it, ids included"):
        val events: juc.ConcurrentLinkedQueue[TestEvent] = juc.ConcurrentLinkedQueue()
        Probe().invoke("--list", event => events.add(event))
        val listed = scala.collection.mutable.ListBuffer[(Text, Text)]()
        val index = paths()

        events.forEach: event =>
          event.nn match
            case TestEvent.TestScheduled(ref, _, _, _, _) =>
              listed.append((ref.path.join("/"), ref.id))

            case _ =>
              ()

        (index.size, List.from(listed.iterator) == index)
      . assert(_ == (6, true))

      test(m"the index names a suite object, and leaves out what an impromptu block declares"):
        val lines = indexed("probably_test.scala")

        ( lines.exists(_.starts("suite\tprobably.Tests\ttesting\tProbably Tests\t")),
          lines.exists(_.starts("open\ttesting\t")),
          lines.exists(_.contains("\tquick one\t")) )
      . assert(_ == (true, true, false))

      test(m"the index is headed by its version, its source and the source's digest"):
        indexed("probably_test.scala").filter(_.starts("#")).map: line =>
          line.cut(": ") match
            case key :: _ => key
            case _        => ""

      . assert(_ == List("# probably tests 3", "# source", "# digest"))

      test(m"the digest in the header is 64 lower-case hex digits"):
        indexed("probably_test.scala").filter(_.starts("# digest: ")).map(_.skip(10))
      . assert: digests =>
          digests.size == 1 && digests.all: digest =>
            digest.length == 64 && digest.stdlib.forall { char => Primitive.indexOf("0123456789abcdef", char) >= 0 }

      test(m"a source's digest is the BLAKE3 of its text, whatever its length"):
        import providers.soundnessProvider
        import alphabets.hexLowerCase

        val lengths: List[Int] =
          List(0, 1, 63, 64, 65, 1023, 1024, 1025, 2048, 2049, 3072, 3073, 5000, 8193, 100000)

        lengths.filter: length =>
          val text: String =
            String(scala.Array.tabulate(length) { index => (32 + index%95).toChar })

          SourceDigest(text) != text.digest[Blake3].serialize[Hex]

      . assert(_ == Nil)

      test(m"a text which is typed and not compiled has the lines of its index"):
        val (errors, records) = surveyed(specimen)
        if errors.nil then records.map(_.line) else errors
      . assert: lines =>
          lines == List
                    ( "suite\tspecimen.Specimen\tspecimen-tests\tSpecimen tests\t6",
                      "test\tspecimen-tests\t\t\tcheck\tat the root\t\t\t8\t",
                      "group\tspecimen-tests\t\t\tNumbers\t\t12",
                      "test\tspecimen-tests\t\tNumbers\tcheck\tin a group\t\tgrouped,slow\t13\t" )

      test(m"a record has its names from the suite's title, and the id they imply"):
        def hex(hash: Int): Text = String.format("%06x", Int.box(hash & 0xffffff)).nn

        def implied(names: List[Text], above: Int = 0): Text = names match
          case name :: Nil  => hex(above ^ hashOf(name))
          case name :: more => implied(more, above + hashOf(name))
          case _            => ""

        surveyed(specimen)(1).bind: record =>
          val named: scala.Option[(scala.List[String], scala.Option[String])] = record match
            case suite: TestsIndex.Record.Suite => scala.Some((scala.List(suite.title), suite.id))
            case group: TestsIndex.Record.Group => group.names.map(_ -> group.id)
            case test: TestsIndex.Record.Test   => test.names.map(_ -> test.id)
            case _                              => scala.None

          named.to(List).map: (names, id) =>
            val path: List[Text] = names.to(List)
            (path.join("/"), id.getOrElse("") == implied(path))

      . assert: result =>
          result == List
                     ( ("Specimen tests", true),
                       ("Specimen tests/at the root", true),
                       ("Specimen tests/Numbers", true),
                       ("Specimen tests/Numbers/in a group", true) )

      test(m"a test's extent is its declaration, and a group's is its whole block"):
        surveyed(specimen)(1).bind: record =>
          val text: scala.Option[Text] = record.extent.map: extent =>
            Primitive.substring(specimen, extent.start, extent.end)

          record match
            case _: TestsIndex.Record.Test  => text.to(List)
            case _: TestsIndex.Record.Group =>
              text.to(List).map: text =>
                text.cut("\n") match
                  case first :: _ => first
                  case _          => ""

            case _                          => Nil

      . assert: result =>
          result == List
                     ( "test(m\"at the root\")",
                       "suite(m\"Numbers\"):",
                       "test(m\"in a group\", n\"grouped\", n\"slow\")" )

      test(m"a test is refused where no Testable says which suite it is for"):
        Orphans.refused
      . assert(_ == List(true))

      test(m"a method declares tests for a named suite, for any suite, or impromptu"):
        demilitarize:
          def named()(using Testable of "testing"): Test.Id = test(m"named")
          def shared[topic <: Label]()(using Testable of topic): Test.Id = test(m"shared")
          def unlisted()(using Testable of Impromptu): Test.Id = test(m"unlisted")
        . map(_.message)
      . assert(_ == Nil)

      test(m"a suite's id is given, or derived from its title"):
        ( Tests.key,
          Probe().key,
          Suite.derive("Honeycomb Tests"),
          Suite.derive("  y\"…\" interpolator (v2) "),
          Suite.derive("…") )
      . assert(_ == ("testing", "probe", "honeycomb-tests", "y-interpolator-v2", "suite"))

      test(m"a suite's id heads the paths of its tests, and its title is still its name"):
        val id = impromptu(test(m"probe"))
        val ref = TestEvent.Ref.of(id)
        (ref.path.head, TestEvent.Ref.of(Tests.id).name, TestEvent.Ref.of(Tests.id).moniker)
      . assert(_ == ("testing", "Probably Tests", "testing"))

      test(m"a suite's id selects its tests, with or without a hyphen in it"):
        val hyphenated = Testable.of[Impromptu](m"Honeycomb Tests", Unset, Unset, "html-5")
        val inside = Test.Id(m"inside", hyphenated, summon[Codepoint])
        val outside = impromptu(test(m"outside"))

        List("html-5", "testing", "html-5/**", "html").map: term =>
          val selection = Selection.parse(List(term))

          ( selection.admits(inside, Entry.Kind.Check, Nil, Nil),
            selection.admits(outside, Entry.Kind.Check, Nil, Nil) )
      . assert(_ == List((true, false), (false, true), (true, false), (false, false)))

      test(m"a test is declared at its suite's position within an impromptu block"):
        impromptu(test(m"probe")).suite.let(_.name.text)
      . assert(_ == "The index of tests")

      test(m"a test's id is the low 24 bits of its hash over the texts of the names"):
        def hashOf(text: Text): Int = Universal.hashCode(text)
        val hash = (hashOf("Probably Tests") + hashOf("group")) ^ hashOf("a quoted name")
        val group = Testable.of[Impromptu](m"group", Testable.of[Impromptu](m"Probably Tests"))
        val expected: Text = String.format("%06x", Int.box(hash & 0xffffff)).nn
        Test.Id(m"a `quoted` name", group, summon[Codepoint]).id == expected
      . assert(_ == true)

    suite(m"Coverage"):
      import galilei.Local.pathOnLocal, systems.javaBaseSystem, strategies.throwUnsafely
      import temporaryDirectories.systemTemporaryDirectory, filesystemBackends.javaBaseFilesystem

      // The recompiled class is loaded from the scratch directory, so every test which reads
      // it is a `check`, run where it stands, not an `assert`, which a parallel runner may
      // defer beyond the loan of the directory.
      temporaryDirectory[Path on Local].open[Scratch](Read & Write): handle ?=>
        val probed: Probed = Probed(handle.stem.encode)

        test(m"a unit is recompiled from its TASTy without problems"):
          probed.plan.problems.to(List)
        . check(_ == Nil)

        test(m"a probe goes at each kind of branch"):
          probed.kinds.to(List)
        . check: kinds =>
            kinds == List("and", "case", "catch", "class", "else", "loop", "method", "then")

        test(m"a unit is found by the source file it was compiled from"):
          probed.sourced.units.map(_.name).to(List)
        . check(_ == List("probably.Casket", "probably.Lottery"))

        test(m"a second plan for the same units finds the same probes"):
          probed.sourced.units.flatMap(_.probes).map(Tuple.fromProductTyped(_))
          == probed.probes.map(Tuple.fromProductTyped(_))
        . check(_ == true)

        test(m"a term which names nothing is a problem"):
          probed.absent.problems.to(List)
        . check(_ == List("no class or source file on the classpath matches probably.Nerissa"))

        // Coverage is on from here: the tests below read what they themselves reached, so they
        // open the collectors a host would leave to the runner, and drain first what anything
        // before them left behind.
        test(m"a test is credited with what it reaches and nothing else"):
          Instrumenter.activate(runtimeClass(this).getClassLoader.nn)
          val casket: Lottery = probed.make(5)
          probed.drained()
          val portia = Coverage.enter("portia")
          casket.choose(1)
          Coverage.exit(portia)
          val bassanio = Coverage.enter("bassanio")
          casket.risky(0)
          casket.sum(2)
          Coverage.exit(bassanio)
          val reached = probed.drained()
          (reached("portia").to(List), reached("bassanio").to(List))
        . check: reached =>
            reached ==
              ( List("case:choose", "else:choose", "method:choose"),
                List("catch:risky", "loop:sum", "method:risky", "method:sum") )

        test(m"a thread started by a test is credited to the test"):
          val casket: Lottery = probed.make(5)
          probed.drained()
          val nerissa = Coverage.enter("nerissa")
          casket.delegate(3)
          Coverage.exit(nerissa)
          probed.drained()("nerissa").to(List)
        . check(_.has("case:choose"))

        // Nothing a test does on its own thread is outside a test — this one's body is inside
        // the bracket of the runner which is running it — so what is credited to no test is
        // seen here, on a thread which has outlived the test which started it.
        test(m"a thread which outlives its test is credited to none"):
          val casket: Lottery = probed.make(5)
          val gate: juc.CountDownLatch = juc.CountDownLatch(1)
          val done: juc.CountDownLatch = juc.CountDownLatch(1)
          probed.drained()
          val gratiano = Coverage.enter("gratiano")
          casket.defer(3, gate, done)
          Coverage.exit(gratiano)
          gate.countDown()
          done.await()
          val reached = probed.drained()

          ( reached("gratiano").to(List).has("case:choose"),
            reached("").to(List).has("case:choose") )
        . check(_ == (false, true))

        test(m"a test run twice is credited with the union"):
          val casket: Lottery = probed.make(5)
          probed.drained()

          List(1, 6).each: value =>
            val shylock = Coverage.enter("shylock")
            casket.choose(value)
            Coverage.exit(shylock)

          probed.drained()("shylock").to(List)
        . check: reached =>
            reached ==
              List("and:choose", "case:choose", "else:choose", "method:choose", "then:choose")

        test(m"a probe counts each time it is reached"):
          val casket: Lottery = probed.make(5)
          probed.drained()
          val antonio = Coverage.enter("antonio")
          casket.sum(4)
          casket.sum(3)
          Coverage.exit(antonio)
          probed.counted()("antonio").map { (probe, count) => (probe, count) }.to(List)
        . check(_ == List(("loop:sum", 7L), ("method:sum", 2L)))

        test(m"what threads started by a test reach is counted for the test"):
          val casket: Lottery = probed.make(5)
          probed.drained()
          val lorenzo = Coverage.enter("lorenzo")
          casket.delegate(3)
          casket.delegate(1)
          casket.choose(3)
          Coverage.exit(lorenzo)
          probed.counted()("lorenzo").filter(_(0) == "method:choose").map(_(1)).to(List)
        . check(_ == List(3L))

        test(m"a test run twice is credited with the sum of its counts"):
          val casket: Lottery = probed.make(5)
          probed.drained()

          List(1, 3).each: value =>
            val jessica = Coverage.enter("jessica")
            casket.choose(value)
            Coverage.exit(jessica)

          probed.counted()("jessica").filter(_(0) == "method:choose").map(_(1)).to(List)
        . check(_ == List(2L))

        test(m"the runner credits a test's body to the test, by its key"):
          val casket: Lottery = probed.make(5)
          probed.drained()
          Chooser(() => casket.choose(1)).invoke("", event => ())

          probed.drained().toList.filter(value => Primitive.startsWith(value(0), "chooser/lead#"))
          . map(_(1).to(List)).to(List)
        . check(_ == List(List("case:choose", "else:choose", "method:choose")))

    suite(m"The plain runner"):
      // `Probe` fails two of its tests on purpose, so the status is 1.
      test(m"A suite's tests are printed one per line, with a summary, and the status answered"):
        val captured = Stdio.capture:
          import stdios.javaLangSystemStdio, termcapDefinitions.basicTermcap
          Suite.run("", Probe())

        val out: Text = captured.out
        (captured.result, out.contains("[pass] "), out.contains("[fail] "), out.contains(" passed, "))
      . assert(_ == (1, true, true, true))

    suite(m"Diagnosis of failures"):
      // The details of every failed test of `Dissected`, by the test's name.
      def details(terms: Text, suite: Suite[?] = Dissected()): scala.List[(Text, TestEvent)] =
        Diagnostician.install(Dissector)
        val events: juc.ConcurrentLinkedQueue[TestEvent] = juc.ConcurrentLinkedQueue()
        suite.invoke(terms, event => events.add(event))

        events.asScala.toList.collect:
          case event@TestEvent.DetailDissection(ref, _, _, _) => ref.name -> event
          case event@TestEvent.DetailCompare(ref, _, _, _)    => ref.name -> event
          case event@TestEvent.DetailMessage(ref, _)          => ref.name -> event

      def rows(terms: Text, name: Text, suite: Suite[?] = Dissected())
      :   List[(Int, Text, Text)] =

        List.from(details(terms, suite).iterator).flatMap:
          case (`name`, TestEvent.DetailDissection(_, _, rows, _)) =>
            rows.map: row => (row.depth, row.code, row.value)

          case _ =>
            Nil

      test(m"--diagnose parses, and defaults to nothing"):
        scala.List("--diagnose=dissect,contrast", "--diagnose=nonsense", "**").map: term =>
          Selection.parse(List(term)).diagnosis.presentations.size
      . assert(_ == scala.List(2, 0, 0))

      test(m"without --diagnose a failure has no details"):
        details("").isEmpty
      . assert(_ == true)

      test(m"a failed predicate is dissected into its intermediate values"):
        rows("--diagnose=dissect,inspect", "arithmetic")
      . assert: rows =>
          rows == List
            ( (0, "x*2 < 9 && x*y > 4", "false"),
              (1, "x*2 < 9", "true"),
              (2, "x*2", "4"),
              (3, "x", "2"),
              (1, "x*y > 4", "false"),
              (2, "x*y", "4"),
              (3, "x", "2"),
              (3, "y", "2") )

      test(m"a failed equality is contrasted, with the expected side closed over"):
        List.from(details("--diagnose=contrast,inspect").iterator).flatMap:
          case ("equality", TestEvent.DetailCompare(_, _, _, rows)) =>
            rows.filter(_.kind == "different").map: row => (row.label, row.left, row.right)

          case _ =>
            Nil
      . assert(_ == List(("age", "30", "31")))

      test(m"a failed coincidence of two numbers is contrasted too"):
        details("--diagnose=contrast,inspect").collect:
          case ("coincidence", TestEvent.DetailCompare(_, left, right, _)) => (left, right)
      . assert(_ == scala.List(("2.5", "1.5")))

      test(m"a rendering supplied by a companion is found without the suite naming it"):
        rows("--diagnose=dissect,inspect", "companion").map(_(2))
      . assert(_.has("the ghost of Hamlet's father"))

      test(m"a rendering imported where the predicate is written is found"):
        rows("--diagnose=dissect,inspect", "imported").map(_(2))
      . assert(_.has("the spectre of Caesar"))

      test(m"a rendering which is a member of the enclosing object is found"):
        rows("--diagnose=dissect,inspect", "member", Heath.Coven()).map(_(2))
      . assert(_.has("the weird sister Hecate"))

      test(m"a predicate which uses a private member is diagnosed by its value alone"):
        details("--diagnose=dissect,inspect", Heath.Coven()).collect:
          case ("private", TestEvent.DetailMessage(_, message)) => message
      . assert(_ == scala.List("2"))

      test(m"a predicate which does not fail again is reported as irreproducible"):
        details("--diagnose=dissect,inspect").collect:
          case ("fickle", TestEvent.DetailDissection(_, _, _, reproducible)) => reproducible
      . assert(_ == scala.List(false))

      test(m"a predicate which throws is reported as far as it got"):
        rows("--diagnose=dissect,inspect", "throwing").map(_(1))
      . assert(_.has("x"))

      test(m"a site which fails repeatedly is diagnosed each time"):
        scala.List("repeated 1", "repeated 2", "repeated 3").map: name =>
          rows("--diagnose=dissect,inspect", name).keep(1).map(_(1))
      . assert(_ == scala.List.fill(3)(List("x + y > 10")))

    suite(m"Queued execution"):
      test(m"--workers parses, and defaults to none"):
        scala.List("--workers=2", "--workers=0", "--workers=-1", "--workers=many", "**")
        . map(term => Selection.parse(List(term)).workers)
      . assert(_ == scala.List(2, 0, 0, 0, 0))

      test(m"an inline run queues nothing"):
        invoked(Probe(), "")(1).filter(_.starts("scheduled:"))
      . assert(_ == scala.Nil)

      test(m"queued and inline runs reach the same verdicts and exit status"):
        val direct = invoked(Probe(), "")
        val queued = invoked(Probe(), "--workers=1")
        (direct(0), queued(0), verdicts(direct(1)) == verdicts(queued(1)))
      . assert(_ == (1, 1, true))

      test(m"every queued assertion is announced before it starts"):
        val labels = invoked(Probe(), "--workers=1")(1)
        scala.List("one", "three", "four", "five").map: name =>
          index(labels, t"scheduled:$name") < index(labels, t"started:$name")
      . assert(_ == scala.List(true, true, true, true))

      test(m"an assertion within `aspirationally` records an aspiration"):
        invoked(Probe(), "")(1).filter(_.starts("completed:six"))
      . assert(_ == scala.List("completed:six:aspire-fail"))

      test(m"a pure aspiration is queued like any other assertion"):
        invoked(Probe(), "--workers=1")(1).filter(_.starts("scheduled:six"))
      . assert(_ == scala.List("scheduled:six"))

      test(m"a check runs inline and its value reaches a later assertion"):
        invoked(Probe(), "--workers=1")(1).filter(_.starts("completed:three"))
      . assert(_ == scala.List("completed:three:pass"))

      test(m"a suite ends only after its last queued assertion, and the run after every suite"):
        val labels = invoked(Probe(), "--workers=1")(1)
        ( index(labels, "suite-ended:inner") > index(labels, "completed:five:fail"),
          labels.last == "run-completed:false",
          index(labels, "suite-ended:probe") > index(labels, "completed:six:aspire-fail") )
      . assert(_ == (true, true, true))

      test(m"several workers reach the same verdicts"):
        verdicts(invoked(Probe(), "--workers=4")(1))
      . assert(_ == verdicts(invoked(Probe(), "")(1)))

      test(m"a suite asking for workers runs its assertions beside one another"):
        verdicts(invoked(Parallel(), "--workers=1")(1))
      . assert(_ == scala.collection.immutable.Set("completed:first:pass", "completed:second:pass"))

      test(m"a suite's workers count for nothing when the host does not queue"):
        verdicts(invoked(Parallel(), "")(1))
      . assert(_ == scala.collection.immutable.Set("completed:first:fail", "completed:second:fail"))

      test(m"an error escaping a worker terminates the run, after the traversal"):
        val (exit, labels) = invoked(Escaping(), "--workers=1")
        (exit, labels.exists(_.starts("run-terminated:")), labels.contains("scheduled:after"))
      . assert(_ == (2, true, true))

    test(n"square", m"square a number", n"quick")(3*3).assert(_ == 9)

    test(m"double every value").over(Axis("n")(1, 2, 3, 4)): n =>
      n*2
    . assert((n, result) => result == n*2)

    test(m"enum companions form axes").over(Codec): codec =>
      codec.ordinal
    . assert((codec, ordinal) => ordinal >= 0 && ordinal < 3)

    test(m"biaxial spread with a gap").over(Axis("x")(1, 2, 3), Axis("y")(10, 20)):
      case (x, y) if x + y != 23 => x*y
    . assert((x, y, result) => result == x*y)

    test(m"a run's duration multiplier defaults to 1"):
      Selection.all.scale
    . assert(_.coincides(1.0))

    test(m"--scale sets the duration multiplier"):
      Selection.parse(List("--scale=2.5")).scale
    . assert(_.coincides(2.5))

    test(m"--scale is not mistaken for a name term"):
      Selection.parse(List("--scale=2")).terms
    . assert(_ == Nil)

    test(m"a non-positive or unparseable scale leaves the default"):
      List("--scale=0", "--scale=-1", "--scale=soon").map(term => Selection.parse(List(term)).scale)
    . assert(_ == List(1.0, 1.0, 1.0))

    test(m"tag: terms parse as sets of alternatives which intersect"):
      Selection.parse(List("tag:slow,network", "tag:nightly")).tags
    . assert(_ == List(Set("slow", "network"), Set("nightly")))

    test(m"not: terms parse as exclusions; an empty one is ignored"):
      Selection.parse(List("not:tag:slow", "not:kind:bench", "not:")).exclusions.map(_.trivial)
    . assert(_ == List(false, false))

    test(m"an open-ended range is a one-sided inclusive bound"):
      Selection.parse(List("N=4..", "N=..64")).constraints
    . assert:
        _ == List
          ( Selection.Constraint.Least("N", 4.0, true),
            Selection.Constraint.Most("N", 64.0, true) )

    test(m"a tag literal is a tag, and a test carries its tags in order"):
      impromptu(test(m"probe", n"slow", n"no-network")).tags.map(_.text)
    . assert(_ == List("slow", "no-network"))

    test(m"a tagged test is admitted by any of a tag: term's alternatives"):
      val id = impromptu(test(m"probe", n"slow", n"network"))

      List("tag:slow", "tag:network,fast", "tag:fast").map: term =>
        Selection.parse(List(term)).admits(id, Entry.Kind.Check, Nil, id.tags)
    . assert(_ == List(true, true, false))

    test(m"repeated tag: terms intersect"):
      val both = impromptu(test(m"probe", n"slow", n"network"))
      val lone = impromptu(test(m"lone", n"slow"))
      val selection = Selection.parse(List("tag:slow", "tag:network"))

      ( selection.admits(both, Entry.Kind.Check, Nil, both.tags),
        selection.admits(lone, Entry.Kind.Check, Nil, lone.tags) )
    . assert(_ == (true, false))

    test(m"not:tag: excludes the tagged tests and keeps the rest"):
      val slow = impromptu(test(m"slow one", n"slow"))
      val quick = impromptu(test(m"quick one"))
      val selection = Selection.parse(List("not:tag:slow"))

      ( selection.admits(slow, Entry.Kind.Check, Nil, slow.tags),
        selection.admits(quick, Entry.Kind.Check, Nil, quick.tags) )
    . assert(_ == (false, true))

    test(m"not: on an axis constraint removes only the matching cells"):
      val id = impromptu(test(m"probe"))
      val axis = Axis("N")(4, 8)
      val selection = Selection.parse(List("not:N=4"))

      ( selection.admits(id, Entry.Kind.Check, List(axis.coordinate(4)), Nil),
        selection.admits(id, Entry.Kind.Check, List(axis.coordinate(8)), Nil),
        selection.admits(id, Entry.Kind.Check, Nil, Nil) )
    . assert(_ == (false, true, true))

    test(m"not: on a kind removes that kind alone"):
      val id = impromptu(test(m"probe"))
      val selection = Selection.parse(List("not:kind:bench"))

      ( selection.admits(id, Entry.Kind.Bench, Nil, Nil),
        selection.admits(id, Entry.Kind.Check, Nil, Nil) )
    . assert(_ == (false, true))

    test(m"not: on an identity removes that test from a wider selection"):
      val kept = impromptu(test(n"kept", m"kept"))
      val dropped = impromptu(test(n"dropped", m"dropped"))
      val selection = Selection.parse(List("**", "not:dropped"))

      ( selection.admits(kept, Entry.Kind.Check, Nil, Nil),
        selection.admits(dropped, Entry.Kind.Check, Nil, Nil) )
    . assert(_ == (true, false))

    test(m"open ranges admit from, and up to, their bounds"):
      val id = impromptu(test(m"probe"))
      val axis = Axis("N")(2, 4, 8)
      val least = Selection.parse(List("N=4.."))
      val most = Selection.parse(List("N=..4"))

      axis.values.map: n =>
        ( least.admits(id, Entry.Kind.Check, List(axis.coordinate(n)), Nil),
          most.admits(id, Entry.Kind.Check, List(axis.coordinate(n)), Nil) )
    . assert(_ == List((false, true), (true, true), (true, false)))

    test(m"a listing retains a spread's axis and its values, as one row"):
      given runner: Runner[Unit] = listing()
      given verdicts: Inclusion[Unit, Verdict] = (_, _, _, _) => ()
      given details: Inclusion[Unit, Verdict.Detail] = (_, _, _, _) => ()

      impromptu:
        test(m"spread", n"axial").over(Axis("n")(1, 2, 3)) { n => n }.assert(_ > 0)

      runner.listed.map: row =>
        ( row.id.name.text,
          row.kind,
          row.tags.map(_.text),
          row.axes.map { axis => (axis.spec.label, axis.values.map(_.text)) } )
    . assert(_ == List(("spread", Entry.Kind.Check, List("axial"), List(("n", List("1", "2", "3"))))))

    test(m"a listing keeps only the cells the selection admits"):
      given runner: Runner[Unit] = listing(List("n=2.."))
      given verdicts: Inclusion[Unit, Verdict] = (_, _, _, _) => ()
      given details: Inclusion[Unit, Verdict.Detail] = (_, _, _, _) => ()

      impromptu(test(m"spread").over(Axis("n")(1, 2, 3)) { n => n }.assert(_ > 0))
      runner.listed.map { row => row.axes.map { axis => axis.values.map(_.text) } }
    . assert(_ == List(List(List("2", "3"))))

    test(m"a declared emergent axis is listed with its bounds and no values"):
      val runner = listing()
      val id = impromptu(test(m"stress"))
      val spec = Axis.Spec("N", Axis.Domain.Integral, emergent = true)
      runner.declare(id, Entry.Kind.Stress, spec, 1.0, 64.0)
      runner.skip(id, Entry.Kind.Stress, Nil, 100L)

      runner.listed.map: row =>
        val axes = row.axes.map: axis =>
          (axis.spec.label, axis.spec.emergent, axis.values, axis.least, axis.most)

        (row.expected, axes)
    . assert(_ == List((100L, List(("N", true, Nil, 1.0, 64.0)))))

    test(m"a declaration for an unlisted test is not reported"):
      val runner = listing(List("kind:bench"))
      val id = impromptu(test(m"stress"))
      runner.declare(id, Entry.Kind.Stress, Axis.Spec("N", Axis.Domain.Integral, true), 1.0, 8.0)
      runner.skip(id, Entry.Kind.Stress, Nil, 100L)
      runner.listed
    . assert(_ == Nil)

