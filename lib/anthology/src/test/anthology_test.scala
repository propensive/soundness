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
package anthology

import java.nio.file.{Files, Paths}

import org.scalajs.linker.interface.{ModuleKind, StandardConfig}

import soundness.*

import errorDiagnostics.stackTracesDiagnostics
import galilei.Local.pathOnLocal
import logging.silentLogging
import probates.cancelProbate
import strategies.throwUnsafely
import systems.javaBaseSystem
import temporaryDirectories.systemTemporaryDirectory
import filesystemBackends.javaBaseFilesystem
import threads.platformThreads
import workingDirectories.javaBaseWorkingDirectory
import environments.javaBaseEnvironment
import anthology.Toolchain.{Edge, Tool, Triple, Universe}

private type JnfPath = java.nio.file.Path

// Inert graph fixtures for toolchain tests: parameterized nodes and pass-through tools which
// record their executions in `executionLog` and never touch the filesystem.
case class TestIr(id: Text) extends Artifact.Ir
case class TestApp(id: Text) extends Artifact.Application

object executionLog:
  // [test-harness] test execution-log object var
  @scala.caps.unsafe.untrackedCaptures
  var entries: List[Text] = Nil

def passTool(label: Text): Tool = new Tool:
  type Settings = Unit

  def name: Text = label
  def initial: Unit = ()

  def run
    ( settings:    Unit,
      input:       Deliverable,
      entryPoints: List[EntryPoint],
      out:         soundness.Path on Local )
    ( using Monitor, System, WorkingDirectory )
    ( using Tactic[Link.Error], (Link.Event is Loggable)^ )
  :   Deliverable =

    executionLog.entries = label :: executionLog.entries
    input

// The default settings of the tool on the edge producing `target`, for assertions on the
// defaults each edge provider declares.
def initialOf(edges: List[Edge], target: Artifact): Any =
  edges.seek(_.target == target).or(panic(m"the suite expects a match")).tool.initial

// The suite's own copy of a macro which a test also compiles, with another answer, and puts on
// the classpath of a compilation that expands it: which of the two answers comes out says whose
// classes the compiler ran (#2854).
object Oracle:
  def provenance(using scala.quoted.Quotes): scala.quoted.Expr[String] =
    scala.quoted.Expr("the tool")

object Tests extends Suite("compiler", m"Anthology Tests") uses soundness.threads:
  def run(): Unit =
    test(m"A single-type-argument Scalac targets the classfile universe"):
      val scalac: Scalac[3.6, Universe.Classfile] = Scalac[3.6](Nil)
      scalac.commandLineArguments
    . assert(_ == Nil)

    test(m"Retargeting a Scalac preserves its options"):
      Scalac[3.8](List(scalacOptions.experimental)).targeting[Universe.Sjsir]
      . commandLineArguments
    . assert(_ == List(t"-experimental"))

    test(m"The classfile universe adds no compiler flags"):
      summon[Universe.Emission[Universe.Classfile]].flags
    . assert(_ == Nil)

    test(m"The sjsir universe adds the -scalajs flag"):
      summon[Universe.Emission[Universe.Sjsir]].flags
    . assert(_ == List(t"-scalajs"))

    test(m"The module system is part of the JavaScript node's identity"):
      Universal.cast[StandardConfig]:
        initialOf(sjsEdges(), anthology.Js(anthology.Js.Module.CommonJs))
      . moduleKind
    . assert(Equatable.Universal.equal(_, ModuleKind.CommonJSModule))

    test(m"The ES-module edge produces an ES module"):
      Universal.cast[StandardConfig]:
        initialOf(sjsEdges(), anthology.Js(anthology.Js.Module.Es))
      . moduleKind
    . assert(Equatable.Universal.equal(_, ModuleKind.ESModule))

    test(m"The browser Wasm edge enables the WebAssembly backend"):
      Universal.cast[StandardConfig](initialOf(sjsEdges(), anthology.Wasm))
      . esFeatures.useWebAssembly
    . assert(_ == true)

    test(m"The dex edge defaults to API level 26"):
      Universal.cast[DexConfiguration](initialOf(dexEdges(), Dex)).minApi
    . assert(_ == 26)

    // The toolchain DAG: path search and validation, checked without invoking any tool.
    val android = Toolchain(jarEdges(), dexEdges(), apkEdges())

    test(m"The classfile-to-APK path routes through dex"):
      android.path(Universe.Classfile, Apk).map(_.target.id)
    . assert(_ == List(t"dex", t"apk"))

    test(m"An executable JAR links directly from classfiles"):
      android.path(Universe.Classfile, Artifact.Jar).map(_.tool.name)
    . assert(_ == List(t"jar"))

    test(m"A format is a zero-length path from itself"):
      android.path(Dex, Dex)
    . assert(_ == Nil)

    test(m"No path exists against the direction of the edges"):
      capture[Link.Error](android.path(Apk, Universe.Classfile)).reason
    . assert(_ == Link.Error.Reason.NoPath(t"apk", t"classfile"))

    test(m"An unregistered edge leaves its format unreachable"):
      capture[Link.Error](Toolchain(jarEdges()).path(Universe.Classfile, Dex)).reason
    . assert(_ == Link.Error.Reason.NoPath(t"classfile", t"dex"))

    test(m"Duplicate edges between the same formats are rejected"):
      capture[Link.Error](Toolchain(dexEdges(), dexEdges())).reason
    . assert(_ == Link.Error.Reason.DuplicateEdge(t"classfile", t"dex"))

    test(m"A cyclic toolchain is rejected"):
      val a = TestIr(t"a")
      val b = TestIr(t"b")
      val cycle = List(Edge(a, b, passTool(t"ab")), Edge(b, a, passTool(t"ba")))
      capture[Link.Error](Toolchain(cycle)).reason
    . assert(_ == Link.Error.Reason.CyclicToolchain)

    test(m"Two shortest paths between formats are ambiguous"):
      val a = TestIr(t"a")
      val b1 = TestIr(t"b1")
      val b2 = TestIr(t"b2")
      val c = TestApp(t"c")

      val diamond =
        Toolchain
          ( List
              ( Edge(a, b1, passTool(t"a-b1")),
                Edge(a, b2, passTool(t"a-b2")),
                Edge(b1, c, passTool(t"b1-c")),
                Edge(b2, c, passTool(t"b2-c")) ) )

      capture[Link.Error](diamond.path(a, c)).reason
    . assert(_ == Link.Error.Reason.AmbiguousPath(t"a", t"c"))

    test(m"Native binaries for different triples are distinct formats"):
      Artifact.Binary(Triple.Arm64MacOs) == Artifact.Binary(Triple.X64Linux)
    . assert(_ == false)

    // Formats declared as data, as a registry declares them, alongside the built-in ones.
    test(m"A declared format is the built-in format of its kind and name"):
      ( Artifact.ir(t"classfile") == Universe.Classfile,
        Artifact.source(t"scala") == ProgrammingLanguage.Scala,
        Artifact(Artifact.Kind.Application, t"apk") == Apk,
        Artifact.application(t"js-es") == Js(Js.Module.Es) )
    . assert(_ == (true, true, true, true))

    test(m"A declared format hashes as the built-in format it equals"):
      val discernible = summon[Artifact is Discernible]
      discernible.hash(Artifact.ir(t"classfile")) == discernible.hash(Universe.Classfile)
    . assert(identity)

    test(m"Formats of different kinds are distinct though their names agree"):
      Artifact.source(t"wasm") == Artifact.application(t"wasm")
    . assert(_ == false)

    test(m"Declared formats are equal when their names are"):
      (Artifact.source(t"proto") == Artifact.source(t"proto"), Artifact.source(t"proto").kind)
    . assert(_ == (true, Artifact.Kind.Source))

    test(m"A toolchain routes through declared formats"):
      val proto = Artifact.source(t"proto")
      val descriptor = Artifact.ir(t"descriptor")

      val edges =
        List
          ( Edge(proto, descriptor, passTool(t"protoc")),
            Edge(descriptor, Artifact.application(t"bundle"), passTool(t"bundle")) )

      Toolchain(edges).path(Artifact.source(t"proto"), Artifact.application(t"bundle")).map(_.tool.name)
    . assert(_ == List(t"protoc", t"bundle"))

    test(m"A declared format reaches the edges registered for its built-in"):
      android.path(Artifact.ir(t"classfile"), Artifact.application(t"apk")).map(_.target.id)
    . assert(_ == List(t"dex", t"apk"))

    supervise:
      val a = TestIr(t"a")
      val b = TestIr(t"b")
      val c = TestApp(t"c")

      val chain =
        Toolchain(List(Edge(a, b, passTool(t"first")), Edge(b, c, passTool(t"second"))))

      // A test which touches the loaned directory is a `check`, which runs where it is written: an
      // `assert` may be deferred until the suite's block has returned, and the loan with it.
      temporaryDirectory[soundness.Path on Local].open[Scratch](Read & Write): handle ?=>
        val scratch: soundness.Path on Local = handle.stem

        test(m"Producing a format runs each path edge's tool in order"):
          supervise:
            executionLog.entries = Nil
            chain.produce(Deliverable.Product(scratch), a, c, scratch)
            executionLog.entries
        . check(_ == List(t"second", t"first"))

        test(m"A setting applying to no path format is rejected"):
          supervise:
            val inapplicable = Toolchain.Setting[Unit](_ => false)(settings => settings)
            val production = Deliverable.Product(scratch)
            capture[Link.Error](chain.produce(production, a, c, scratch, List(inapplicable))).reason
        . check(_ == Link.Error.Reason.InapplicableSetting)

        // Cross-family settings are rejected before any tool runs, so these paths are checkable
        // without invoking D8, the Scala.js linker or the bundler.
        val emission = Deliverable.Emission(scratch, LocalClasspath())

        test(m"A dex setting is not applicable on a JAR path"):
          supervise:
            val settings = List(dexOptions.minApi(24))
            val toolchain = Toolchain(jarEdges())

            capture[Link.Error]
              ( toolchain.produce(emission, Universe.Classfile, Artifact.Jar, scratch, settings) )
            . reason
        . check(_ == Link.Error.Reason.InapplicableSetting)

        test(m"An sjs setting is not applicable on a dex path"):
          supervise:
            val settings = List(linkerOptions.optimize.fast)
            val toolchain = Toolchain(dexEdges())

            capture[Link.Error](toolchain.produce(emission, Universe.Classfile, Dex, scratch, settings))
            . reason
        . check(_ == Link.Error.Reason.InapplicableSetting)

        test(m"A native setting is not applicable on a JavaScript path"):
          supervise:
            val settings = List(nativeOptions.gc.immix)
            val target = anthology.Js(anthology.Js.Module.Es)
            val toolchain = Toolchain(sjsEdges())

            capture[Link.Error](toolchain.produce(emission, Universe.Sjsir, target, scratch, settings))
            . reason
        . check(_ == Link.Error.Reason.InapplicableSetting)

    test(m"JAR and library packaging edges need no evidence"):
      jarEdges().map(_.target.id)
    . assert(_ == List(t"jar", t"library-classfile", t"library-sjsir", t"library-nir"))

    test(m"A library JAR's universe must match its compilation's"):
      capture[Link.Error](Toolchain(jarEdges()).path(Universe.Sjsir, Library(Universe.Nir))).reason
    . assert(_ == Link.Error.Reason.NoPath(t"sjsir", t"library-nir"))

    test(m"An sjsir compilation cannot be packaged as an executable JAR"):
      capture[Link.Error](Toolchain(jarEdges()).path(Universe.Sjsir, Artifact.Jar)).reason
    . assert(_ == Link.Error.Reason.NoPath(t"sjsir", t"jar"))

    test(m"A classfile compilation cannot be linked as JavaScript"):
      val target = anthology.Js(anthology.Js.Module.Es)
      capture[Link.Error](Toolchain(sjsEdges()).path(Universe.Classfile, target)).reason
    . assert(_ == Link.Error.Reason.NoPath(t"classfile", t"js-es"))

    test(m"WASI 0.3 is unreachable without an edge producing it"):
      val target = Wasi(Wasi.Version.Wasip3)
      capture[Link.Error](Toolchain(sjsEdges()).path(Universe.Sjsir, target)).reason
    . assert(_ == Link.Error.Reason.NoPath(t"sjsir", t"wasip3"))

    // The `component` and `wasm-object` universes are nodes without edges: LIRA's registry
    // names them, and composition tools will register into them, but no Soundness tool yet
    // produces or consumes either.
    test(m"The component universe is a node awaiting edges"):
      capture[Link.Error](Toolchain(sjsEdges()).path(Universe.Sjsir, Component)).reason
    . assert(_ == Link.Error.Reason.NoPath(t"sjsir", t"component"))

    test(m"The wasm-object universe is a node awaiting edges"):
      capture[Link.Error](Toolchain(sjsEdges()).path(WasmObject, Wasi(Wasi.Version.Wasip1))).reason
    . assert(_ == Link.Error.Reason.NoPath(t"wasm-object", t"wasip1"))

    test(m"The AXML encoder emits the binary-XML chunk header"):
      val axml = Axml.encode(Axml.Element(t"manifest", Nil, Nil))
      // The first four bytes are the chunk header the fixture is known to carry.
      List(0, 1, 2, 3).map(axml.readUnchecked(_).toInt & 0xff)
    . assert(_ == List(0x03, 0x00, 0x08, 0x00))

    test(m"The AXML total-size field equals the encoded length"):
      val axml = Axml.encode(Axml.Element(t"manifest", Nil, Nil))
      // The offsets probed are those of the AXML header, which the fixture is known to carry.
      def u8(index: Int): Int = axml.readUnchecked(index).toInt & 0xff
      val declared = u8(4) | (u8(5) << 8) | (u8(6) << 16) | (u8(7) << 24)
      declared == axml.length
    . assert(_ == true)

    test(m"The APK edge defaults to API level 26"):
      Universal.cast[Apk.Configuration](initialOf(apkEdges(), Apk)).minApi
    . assert(_ == 26)

    test(m"The APK API level configures both dexing and packaging"):
      val setting = apkOptions.minApi(24)

      ( Universal.cast[DexConfiguration](setting.edit(Dex, initialOf(dexEdges(), Dex))).minApi,
        Universal.cast[Apk.Configuration](setting.edit(Apk, initialOf(apkEdges(), Apk))).minApi )
    . assert(_ == (24, 24))

    test(m"The WASI component edge is not available without toolchain and WIT world"):
      demilitarize:
        sjsEdges.wasi()
    . assert(!_.nil)

    test(m"A well-formed compiler session block compiles cleanly"):
      demilitarize:
        val classpath: LocalClasspath = ???

        Scalac[3.8](Nil).on(classpath).session:
          val process = compilation.compile(Map(t"a.scala" -> t"class A"))
          process.errors

        ()
    . assert(_ == Nil)

    // Aspirational: the handle's fresh capability and the borrow expressed in `compile`'s
    // result type record the intent, but rejecting these statically awaits further
    // separation-checker support (as telekinesis's `Http.Session.fetch` notes for its own
    // borrow).
    aspirationally:
      test(m"A compiler session handle cannot escape its scope"):
        demilitarize:
          val classpath: LocalClasspath = ???
          val leaked = Scalac[3.8](Nil).on(classpath).session(compilation)
        . map(_.message)
      . assert(!_.nil)

    aspirationally:
      test(m"A live compile process cannot span a further compile"):
        demilitarize:
          val classpath: LocalClasspath = ???

          Scalac[3.8](Nil).on(classpath).session:
            val process1 = compilation.compile(Map(t"a.scala" -> t"class A"))
            val process2 = compilation.compile(Map(t"b.scala" -> t"class B"))
            process1.errors
      . assert(!_.nil)

    // The OCI edge itself needs only a WIT world (the component is linked by the preceding
    // edge, whose provider probes the WASI toolchain), so its graph shape is checkable without
    // `wasm-tools` installed.
    val ociToolchain =
      val world = Wasi.World(unsafely(temporaryDirectory / Uuid()(using capricious.Random.global)), t"main")
      Toolchain(ociEdges()(using world))

    test(m"An OCI image is unreachable from a classfile compilation"):
      capture[Link.Error](ociToolchain.path(Universe.Classfile, OciImage)).reason
    . assert(_ == Link.Error.Reason.NoPath(t"classfile", t"oci"))

    test(m"An OCI image is unreachable without the component edge"):
      capture[Link.Error](ociToolchain.path(Universe.Sjsir, OciImage)).reason
    . assert(_ == Link.Error.Reason.NoPath(t"sjsir", t"oci"))

    test(m"An OCI image config defaults to the wasm/wasip2 platform"):
      val config = OciConfiguration()
      (config.architecture, config.os)
    . assert(_ == (t"wasm", t"wasip2"))

    test(m"An sjsir compilation is not a native compilation"):
      demilitarize:
        val compilation: Compilation[Universe.Sjsir] = ???
        val native: Compilation[Universe.Nir] = compilation
    . assert(!_.nil)

    test(m"Compiling into the nir universe requires plugin evidence"):
      demilitarize:
        summon[Universe.Emission[Universe.Nir]]
    . assert(!_.nil)

    test(m"Triples render as LLVM target triples"):
      Triple.Arm64MacOs.text
    . assert(_ == t"arm64-apple-darwin")

    // An end-to-end exercise of the portable pipeline—compile with `-scalajs`, then link as
    // JavaScript—which runs only when a cached proscala toolchain (whose distribution includes
    // the Scala.js runtime JARs) can be found.
    val source: Text =
      t"""|object Main:
          |  def main(args: scala.Array[String]): Unit = println("hello")
          |""".s.stripMargin.tt

    sjsClasspath().let: classpath =>
      supervise:
        temporaryDirectory[soundness.Path on Local].open[Scratch](Read & Write): handle ?=>
          val out: soundness.Path on Local = handle.stem

          val process =
            Scalac[3.8](Nil).targeting[Universe.Sjsir]
              (classpath)(Map(t"hello.scala" -> source), out)

          test(m"A portable compilation succeeds"):
            process.complete()
          . check(_ == Compiler.Result.Success)

          test(m"A portable compilation emits sjsir"):
            Files.list(Paths.get(out.encode.s)).nn.iterator.nn.asScala
            . exists { file => Universal.toString(file.getFileName.nn).endsWith(".sjsir") }
          . check(_ == true)

          temporaryDirectory[soundness.Path on Local].open[Scratch](Read & Write): handle ?=>
            val linked: soundness.Path on Local = handle.stem

            test(m"Linking as JavaScript produces a nonempty main.js"):
              Toolchain(sjsEdges()).produce
                ( Deliverable.Emission(out, classpath),
                  Universe.Sjsir,
                  anthology.Js(anthology.Js.Module.Es),
                  linked,
                  Nil,
                  List(EntryPoint(Fqcn(t"Main"))) )
              . pipe: artifact =>
                  Files.size(Paths.get(artifact.encode.s))
            . check(_ > 100L)

            test(m"Packaging an sjsir library JAR produces a nonempty archive"):
              Toolchain(jarEdges()).produce
                ( Deliverable.Emission(out, classpath),
                  Universe.Sjsir,
                  Library(Universe.Sjsir),
                  linked )
              . pipe: artifact =>
                  Files.size(Paths.get(artifact.encode.s))
            . check(_ > 100L)

    // The packaging pipeline: compile against the fork standard library alone, link an
    // executable JAR, and run it under `java -jar`.
    proscalaLibrary().let: lib =>
      supervise:
        val jars = List("scala-library.jar", "scala3-library.jar").map(lib.resolve(_).nn)
        val classpath =
          LocalClasspath(jars.map { jar => Classpath.Entry.Jar(Universal.toString(jar).tt) }*)
        temporaryDirectory[soundness.Path on Local].open[Scratch](Read & Write): handle ?=>
          val out: soundness.Path on Local = handle.stem

          val process = Scalac[3.8](Nil)(classpath)(Map(t"hello.scala" -> source), out)

          test(m"A classfile compilation succeeds"):
            process.complete()
          . check(_ == Compiler.Result.Success)

          test(m"The compiler reports its version"):
            Scalac[3.8](Nil).version
          . assert(_.starts(t"3."))

          test(m"A compilation reports the version of the compiler that ran it"):
            process.version
          . assert(_ == Scalac.version)

          test(m"The Java compiler reports the runtime's version"):
            Javac(Nil).version
          . assert(_ == Universal.toString(Runtime.version().nn).tt)

          // A diagnostic names its source as the caller did: one which names its sources by
          // path can find the source again, and can tell apart two whose last segments agree.
          val wrong: Text = t"class Wrong:\n  def measure: Int = \"for measure\"\n"

          test(m"A notice names a source given by its path whole"):
            temporaryDirectory[soundness.Path on Local].open[Scratch](Read & Write): handle ?=>
              val stem: soundness.Path on Local = handle.stem
              val sources = Map(t"lib/vienna/src/core/vienna.scala" -> wrong)
              val failing = Scalac[3.8](Nil)(classpath)(sources, stem)
              failing.complete()
              failing.notices.map(_.file).to[List]
          . check(_ == List(t"lib/vienna/src/core/vienna.scala"))

          test(m"Notices tell apart two sources whose last segments agree"):
            temporaryDirectory[soundness.Path on Local].open[Scratch](Read & Write): handle ?=>
              val stem: soundness.Path on Local = handle.stem
              val other: Text = t"class Other:\n  def measure: Int = \"for measure\"\n"

              val sources =
                Map(t"src/core/vienna.scala" -> wrong, t"src/core-jvm/vienna.scala" -> other)

              val failing = Scalac[3.8](Nil)(classpath)(sources, stem)
              failing.complete()
              val files: List[Text] = failing.notices.map(_.file)
              val core = t"src/core/vienna.scala"
              val jvm = t"src/core-jvm/vienna.scala"

              ( files.exists(_ == core),
                files.exists(_ == jvm),
                files.all { file => file == core || file == jvm } )
          . check(_ == (true, true, true))

          // A compiler recurses as deeply as its source is nested, and on a thread with too
          // little stack it ends with a `StackOverflowError`: an error which is not `NonFatal`.
          // The compilation must end with a result all the same, and not leave `complete()`
          // waiting for a task which has died. A megabyte is too little for an expression
          // nested five hundred deep, whichever phase meets it first.
          val deep: Text =
            val expression = "(1 + ".repeat(500).nn+"1"+")".repeat(500).nn
            t"object Deep:\n  def value(): Int = $expression\n"

          test(m"A compiler which exhausts its thread's stack completes with a crash"):
            temporaryDirectory[soundness.Path on Local].open[Scratch](Read & Write): handle ?=>
              val stem: soundness.Path on Local = handle.stem
              given Threading = threads.stackThreads(1.mib)

              supervise:
                Scalac[3.8](Nil)(classpath)(Map(t"deep.scala" -> deep), stem).complete() match
                  case Compiler.Result.Crash(trace) => trace.className
                  case Compiler.Result.Success      => t"success"
                  case Compiler.Result.Failure      => t"failure"
          . check(_ == t"StackOverflowError")

          test(m"A compiler which crashed leaves the next compilation a working one"):
            temporaryDirectory[soundness.Path on Local].open[Scratch](Read & Write): handle ?=>
              val stem: soundness.Path on Local = handle.stem
              Scalac[3.8](Nil)(classpath)(Map(t"hello.scala" -> source), stem).complete()
          . check(_ == Compiler.Result.Success)

          // Byte determinism (LIRA §17): the same sources under the same compiler yield the same
          // bytes, which a build tool relies on to check a rebuild by comparison. The TASTy UUID
          // is a hash of the file's own sections, and virtual sources carry the names they were
          // given, so neither the run nor the output directory leaves a trace.
          test(m"Compiling the same sources twice yields byte-identical output"):
            temporaryDirectory[soundness.Path on Local].open[Scratch](Read & Write): handle ?=>
              val again: soundness.Path on Local = handle.stem
              Scalac[3.8](Nil)(classpath)(Map(t"hello.scala" -> source), again).complete()

              def emitted(root: JnfPath): scala.List[(String, String)] =
                Files.walk(root).nn.iterator.nn.asScala.to(scala.List)
                . filter(Files.isRegularFile(_))
                . map: file =>
                    val hex = java.util.HexFormat.of().nn.formatHex(Files.readAllBytes(file)).nn
                    (Universal.toString(root.relativize(file).nn), hex)
                . sortBy(_(0))

              val first = emitted(Paths.get(out.encode.s).nn)
              (first.length > 1, first == emitted(Paths.get(again.encode.s).nn))
          . check(_ == (true, true))

          // The compiler asks whether it is still wanted after each phase of each source, so
          // one which is aborted as it starts stops long before its back end, and writes
          // nothing. A compiler which is not stopped writes this source's classes.
          test(m"An aborted compilation stops before it writes anything"):
            temporaryDirectory[soundness.Path on Local].open[Scratch](Read & Write): handle ?=>
              val stopped: soundness.Path on Local = handle.stem
              val process = Scalac[3.8](Nil)(classpath)(Map(t"hello.scala" -> source), stopped)
              process.abort()
              process.complete()

              val written: Boolean =
                Files.walk(Paths.get(stopped.encode.s)).nn.iterator.nn.asScala
                . exists(Files.isRegularFile(_))

              (process.cancelled, written)
          . check(_ == (true, false))

          temporaryDirectory[soundness.Path on Local].open[Scratch](Read & Write): handle ?=>
            val linked: soundness.Path on Local = handle.stem

            test(m"Linking a JAR produces a runnable artifact"):
              Toolchain(jarEdges()).produce
                ( Deliverable.Emission(out, classpath),
                  Universe.Classfile,
                  Artifact.Jar,
                  linked,
                  List(jarOptions.name(t"app.jar")),
                  List(EntryPoint(Fqcn(t"Main"))) )
              . pipe: artifact =>
                  mute[Exec.Event](sh"java -jar $artifact".exec[Text]()).trim
            . check(_ == t"hello")

            // The whole point of source nodes: one path from `.scala` text to a runnable JAR, with
            // the compiler and the bundler both selected by the path rather than named by the caller.
            test(m"One path compiles Scala source and runs the JAR it produces"):
              val toolchain = Toolchain(List(scalacEdges.classfile(Scalac[3.8](Nil))), jarEdges())
              temporaryDirectory[soundness.Path on Local].open[Scratch](Read & Write): handle ?=>
                val staged: soundness.Path on Local = handle.stem

                toolchain.produce
                  ( Deliverable.Sources(Map(t"hello.scala" -> source), classpath),
                    ProgrammingLanguage.Scala,
                    Artifact.Jar,
                    staged,
                    List(jarOptions.name(t"whole.jar")),
                    List(EntryPoint(Fqcn(t"Main"))) )

                . pipe: artifact =>
                    mute[Exec.Event](sh"java -jar $artifact".exec[Text]()).trim
            . check(_ == t"hello")

            test(m"A compile edge reports a failing compilation with its diagnostics"):
              val toolchain = Toolchain(List(scalacEdges.classfile(Scalac[3.8](Nil))))
              temporaryDirectory[soundness.Path on Local].open[Scratch](Read & Write): handle ?=>
                val staged: soundness.Path on Local = handle.stem
                val bad = Map(t"bad.scala" -> t"class Bad:\n  def x: Int = \"nope\"\n")

                capture[Link.Error]
                  ( toolchain.produce
                      ( Deliverable.Sources(bad, classpath),
                        ProgrammingLanguage.Scala,
                        Universe.Classfile,
                        staged ) )

                . reason match
                    case Link.Error.Reason.CompilationFailed(notices) =>
                      notices.filter(_.importance == Compiler.Importance.Error).map(_.file).to[List]

                    case _ => List()
            . check(_ == List(t"bad.scala"))

            test(m"Linking as DEX produces an archive containing classes.dex"):
              Toolchain(dexEdges()).produce
                ( Deliverable.Emission(out, classpath), Universe.Classfile, Dex, linked )
              . pipe: artifact =>
                  val zipfile = java.util.zip.ZipFile(artifact.encode.s)

                  try zipfile.entries.nn.asScala.exists(_.getName == "classes.dex")
                  finally zipfile.close()
            . check(_ == true)

            // Warm-session compilations: one retained compiler context across several compiles.
            val alpha = Map(t"alpha.scala" -> t"class Alpha:\n  def x: Int = 42\n")
            val beta = Map(t"beta.scala" -> t"class Beta:\n  def alpha: Alpha = Alpha()\n")

            test(m"A session's second compile sees the first compile's symbols"):
              Scalac[3.8](Nil).on(classpath).session:
                alpha.compile().complete()
                compilation.compile(beta).complete()
            . check(_ == Compiler.Result.Success)

            test(m"A failed compile leaves the session usable"):
              Scalac[3.8](Nil).on(classpath).session:
                val bad = Map(t"gamma.scala" -> t"class Gamma:\n  def x: Int = \"nope\"\n")
                val failure = bad.compile().complete()
                (failure, alpha.compile().complete())
            . check(_ == (Compiler.Result.Failure, Compiler.Result.Success))

            test(m"A session compile exposes its classfiles in memory"):
              Scalac[3.8](Nil).on(classpath).session:
                val process = alpha.compile()
                process.complete()
                process.classfiles.defines(Classpath / "Alpha.class")
            . check(_ == true)

            test(m"A session compile's classfiles load from memory"):
              Scalac[3.8](Nil).on(classpath).session:
                val process = alpha.compile()
                process.complete()
                val delegation = Classloader.Delegation.Preferential
                val loader = process.classfiles.classloader(delegation, Classloader[Tests.type])
                loader.on(t"Alpha").let(alpha => Universal.eq(alpha.getClassLoader, loader.java))
            . check(_ == true)

            test(m"A session compile's updates report progress and completion"):
              Scalac[3.8](Nil).on(classpath).session:
                val process = alpha.compile()
                process.complete()

                var progressed: Int = 0

                process.updates.records.each:
                  case Compiler.Process.Update.Progressed(_) => progressed += 1
                  case Compiler.Process.Update.Noticed(_)    => ()

                progressed > 0
            . check(_ == true)

            temporaryDirectory[soundness.Path on Local].open[Scratch](Read & Write): handle ?=>
              val saved: soundness.Path on Local = handle.stem

              test(m"Saved session output appears on disk"):
                Scalac[3.8](Nil).on(classpath).session:
                  alpha.compile().complete()
                  val process = beta.compile()
                  process.complete()
                  process.save(saved)

                Files.exists(Paths.get(saved.encode.s).nn.resolve("Beta.class"))
              . check(_ == true)

    // A process is written by its compiler's thread and read by its caller's, so its counts
    // and its notices are atomic cells: none is lost when several threads report at once.
    suite(m"A compilation's notices"):
      import proscenium.dysasymptotics.linearSize // the test counts a list of notices once

      def notice(importance: Compiler.Importance): Compiler.Notice =
        Compiler.Notice(importance, t"verona.scala", t"a brawl in the street", Unset)

      test(m"every notice reported from several threads at once is kept"):
        val process: Compiler.Process = Compiler.Process(t"3")

        val reporters: List[Thread] = (0 until 8).to(List).map: index =>
          val importance =
            if index%2 == 0 then Compiler.Importance.Error else Compiler.Importance.Warning

          val runnable: Runnable = () => (0 until 2000).each { _ => process.put(notice(importance)) }
          Thread(runnable).tap(_.start())

        reporters.each(_.join())
        (process.errors, process.warnings, process.notices.size)
      . assert(_ == (8000, 8000, 16000))

      test(m"notices are read oldest first"):
        val process: Compiler.Process = Compiler.Process(t"3")
        process.put(notice(Compiler.Importance.Warning))
        process.put(notice(Compiler.Importance.Error))
        process.notices.map(_.importance)
      . assert(_ == List(Compiler.Importance.Warning, Compiler.Importance.Error))

    // of the protocol: each is encoded here as derived, and read both ways.
    suite(m"The driver's protocol"):
      import ScalacChannel.{Classfile, Extent, Patch, Place, Signal}

      val noticed: Signal =
        Signal.Noticed
          ( 2, t"verona.scala", t"type mismatch", Extent(1, 2, 3, 4), t"<markup>", Unset, Nil, Nil )

      val bare: Signal =
        Signal.Noticed(1, t"unknown", t"a warning", Unset, Unset, t"p.1.7", Nil, Nil)

      val remedied: Signal.Noticed =
        Signal.Noticed
          ( 2, t"verona.scala", t"not found: Tybalt", Extent(1, 2, 3, 4), Unset, Unset,
            List
              ( Place(t"mantua.scala", Extent(5, 6, 7, 8), t"Tybalt is defined here"),
                Place(t"unknown", Unset, t"and is not imported") ),
            List
              ( Patch(0, t"Import Tybalt", t"verona.scala", Extent(0, 0, 0, 0), t"import capulet.Tybalt\n"),
                Patch(1, t"Name him in full", t"verona.scala", Extent(1, 2, 1, 8), t"capulet.Tybalt"),
                Patch(1, t"Name him in full", t"verona.scala", Extent(4, 2, 4, 8), t"capulet.Tybalt") ) )

      val mended: Signal = remedied
      val progressed: Signal = Signal.Progressed(40, t"typer")
      val polled: Signal = Signal.Polled

      test(m"A notice is read as it is derived"):
        ScalacChannel.signal(noticed.pojo)
      . assert(_ == noticed)

      test(m"A notice with no span or markup is read as it is derived"):
        ScalacChannel.signal(bare.pojo)
      . assert(_ == bare)

      test(m"A notice with related places and fixes is read as it is derived"):
        ScalacChannel.signal(mended.pojo)
      . assert(_ == mended)

      test(m"A notice's related places and fixes become the notice's own"):
        val notice = ScalacChannel.notice(remedied)

        (notice.related.map(_.message), notice.fixes.map(_.title),
            notice.fixes.map(_.edits.map(_.replacement)))
      . assert: result =>
          result == (List(t"Tybalt is defined here", t"and is not imported"),
              List(t"Import Tybalt", t"Name him in full"),
              List(List(t"import capulet.Tybalt\n"), List(t"capulet.Tybalt", t"capulet.Tybalt")))

      test(m"Progress is read as it is derived"):
        ScalacChannel.signal(progressed.pojo)
      . assert(_ == progressed)

      test(m"A poll is read as it is derived"):
        ScalacChannel.signal(polled.pojo)
      . assert(_ == polled)

      test(m"The derived decoder reads a notice as the hand-written one does"):
        noticed.pojo.as[Signal]
      . assert(_ == ScalacChannel.signal(noticed.pojo))

      test(m"The derived decoder reads related places and fixes as the hand-written one does"):
        mended.pojo.as[Signal]
      . assert(_ == ScalacChannel.signal(mended.pojo))

      // A record which holds bytes has no derived encoder under capture checking (#1752), so
      // this one is put together from its leaves.
      test(m"Classfiles are read from their paths and bytes"):
        val juliet: Pojo = Pojo(scala.Array[Object](t"/verona/Juliet.class".pojo, Data(1, 2, 3).pojo))
        ScalacChannel.classfiles(Pojo(scala.Array[Object](juliet)))
      . assert(_ == List(Classfile(t"/verona/Juliet.class", Data(1, 2, 3))))

    // The compiler's classloader. With no choice made the compiler is a copy of the suite's own,
    // defined apart from it; `supplied` is the compiler's jars, over the platform's classloader,
    // as a tool which has them would give them. The suite is run from a single JAR, which holds
    // the compiler among everything else, so the jars are the ones the build resolved.
    test(m"The compiler's own jars are in the build's cache"):
      compilerClasspath().present
    . assert(_ == true)

    compilerClasspath().let: compilerClasspath =>
      proscalaLibrary().let: lib =>
        supervise:
          val entries: List[Classpath.Entry.Directory | Classpath.Entry.Jar] =
            List("scala-library.jar", "scala3-library.jar").map: jar =>
              Classpath.Entry.Jar(Universal.toString(lib.resolve(jar).nn).tt)

          val classpath = LocalClasspath(entries*)
          val delegation = Classloader.Delegation.Deferential
          val supplied: Scalac.Loading = Scalac.Loading(compilerClasspath.classloader(delegation))

          // Compiles a macro's implementation, then an expansion of it with that on the
          // classpath, runs the result, and gives the macro's answer.
          def provenance()(using Scalac.Loading): Text =
            val oracle =
              t"""|package anthology
                  |import scala.quoted.*
                  |object Oracle:
                  |  def provenance(using Quotes): Expr[String] = Expr("the classpath")
                  |""".s.stripMargin.tt

            val seer = t"object Seer:\n  inline def provenance: String = $${anthology.Oracle.provenance}\n"
            val prophecy = t"object Prophecy:\n  val provenance: String = Seer.provenance\n"

            temporaryDirectory[soundness.Path on Local].open[Scratch](Read & Write): handle ?=>
              val first: soundness.Path on Local = handle.stem

              temporaryDirectory[soundness.Path on Local].open[Scratch](Read & Write): handle ?=>
                val second: soundness.Path on Local = handle.stem
                Scalac[3.8](Nil)(classpath)(Map(t"oracle.scala" -> oracle), first).complete()

                val macros = Classpath.Entry.Directory(t"${first.encode}/")
                val sources = Map(t"seer.scala" -> seer, t"prophecy.scala" -> prophecy)
                Scalac[3.8](Nil)(LocalClasspath((macros :: entries)*))(sources, second).complete()

                val output = Classpath.Entry.Directory(t"${second.encode}/")
                val loader = LocalClasspath((output :: entries)*).classloader(delegation)
                val prophecyClass = loader.java.loadClass("Prophecy").nn
                Universal.toString(prophecyClass.getMethod("provenance").nn.invoke(null)).tt

          test(m"A compiler which shares the tool's classloader expands the tool's macro"):
            provenance()(using Scalac.Loading.Shared)
          . check(_ == t"the tool")

          test(m"The compiler expands the classpath's macro, not the tool's"):
            provenance()
          . check(_ == t"the classpath")

          test(m"A compiler in a classloader it is given expands the classpath's macro"):
            provenance()(using supplied)
          . check(_ == t"the classpath")

          test(m"A classloader without a compiler is rejected where it is chosen"):
            safely(Scalac.Loading(classloaders.platformClassloader)).absent
          . check(_ == true)

          test(m"A compiler in a classloader it is given reports its own version"):
            Scalac[3.8](Nil).version(using supplied)
          . check(_ == Scalac.version)

          // A type mismatch, compiled for its marked-up message (#2855), with whatever the
          // compilation wrote to the console. The loading is made inside, so that a compiler
          // loaded for it first sees the console as it is captured.
          def mismatch(loading: () => Scalac.Loading): (List[Compiler.Notice], Text) =
            noticed(Map(t"mismatch.scala" -> t"val juliet: Int = \"Capulet\"\n"), loading)

          def noticed(source: Map[Text, Text], loading: () => Scalac.Loading)
          :   (List[Compiler.Notice], Text) =

            val bytes = java.io.ByteArrayOutputStream()
            val stream = java.io.PrintStream(bytes, true)
            val out0 = java.lang.System.out
            val err0 = java.lang.System.err
            java.lang.System.setOut(stream)
            java.lang.System.setErr(stream)

            try
              scala.Console.withOut(stream):
                scala.Console.withErr(stream):
                  temporaryDirectory[soundness.Path on Local].open[Scratch](Read & Write): handle ?=>
                    val out: soundness.Path on Local = handle.stem
                    given Scalac.Loading = loading()
                    val scalac = Scalac[3.9](List(scalacOptions.semanticDiagnostics))
                    val process = scalac(classpath)(source, out)
                    process.complete()
                    (process.notices, Universal.toString(bytes).tt)

            finally
              java.lang.System.setOut(out0)
              java.lang.System.setErr(err0)

          val (sharedNotices, sharedConsole) = mismatch(() => Scalac.Loading.Shared)

          val (ownNotices, ownConsole) = mismatch(() => Scalac.Loading.Own)

          val (suppliedNotices, suppliedConsole) =
            mismatch(() => Scalac.Loading(compilerClasspath.classloader(delegation)))

          test(m"A shared compiler's semantic diagnostic keeps its markup"):
            sharedNotices.map(_.markup.present)
          . check(_ == List(true))

          test(m"The compiler's semantic diagnostic keeps its markup"):
            ownNotices.map(_.markup.present)
          . check(_ == List(true))

          test(m"A supplied compiler's semantic diagnostic keeps its markup"):
            suppliedNotices.map(_.markup.present)
          . check(_ == List(true))

          test(m"The compiler's notices are the shared compiler's"):
            ownNotices
          . check(_ == sharedNotices)

          test(m"A supplied compiler's notices are the shared compiler's"):
            suppliedNotices
          . check(_ == sharedNotices)

          // A method which takes an empty list of arguments, named without one: the compiler
          // says what would mend it, and where.
          val unapplied =
            Map(t"unapplied.scala" -> t"def fool(): Int = 1\nval lear: Int = fool\n")

          val (sharedMended, _) = noticed(unapplied, () => Scalac.Loading.Shared)
          val (ownMended, _) = noticed(unapplied, () => Scalac.Loading.Own)

          test(m"A notice has the fix the compiler offers, and where it is to be made"):
            sharedMended.bind(_.fixes).bind(_.edits).map: edit =>
              (edit.file, edit.replacement)
          . check(_ == List((t"unapplied.scala", t"()")))

          test(m"A notice's fix has the compiler's title"):
            sharedMended.bind(_.fixes).map(_.title).all(_ != t"")
          . check(_ == true)

          test(m"The compiler's fixes are the shared compiler's"):
            ownMended
          . check(_ == sharedMended)

          test(m"The compiler prints no semantic diagnostic to the console"):
            ownConsole
          . check(_ == t"")

          test(m"A shared compiler prints no semantic diagnostic to the console"):
            sharedConsole
          . check(_ == t"")

          test(m"A supplied compiler prints no semantic diagnostic to the console"):
            suppliedConsole
          . check(_ == t"")

          val alpha = Map(t"alpha.scala" -> t"class Alpha:\n  def x: Int = 42\n")
          val beta = Map(t"beta.scala" -> t"class Beta:\n  def alpha: Alpha = Alpha()\n")
          val bad = Map(t"gamma.scala" -> t"class Gamma:\n  def x: Int = \"nope\"\n")

          test(m"A supplied compiler's session sees its first compile's symbols"):
            given Scalac.Loading = supplied
            Scalac[3.8](Nil).on(classpath).session:
              alpha.compile().complete()
              compilation.compile(beta).complete()
          . check(_ == Compiler.Result.Success)

          test(m"A failed compile leaves a supplied compiler's session usable"):
            given Scalac.Loading = supplied
            Scalac[3.8](Nil).on(classpath).session:
              val failure = bad.compile().complete()
              (failure, alpha.compile().complete())
          . check(_ == (Compiler.Result.Failure, Compiler.Result.Success))

          test(m"A supplied compiler's session keeps semantic markup"):
            given Scalac.Loading = supplied
            Scalac[3.9](List(scalacOptions.semanticDiagnostics)).on(classpath).session:
              val process = bad.compile()
              process.complete()
              process.notices.map(_.markup.present)
          . check(_ == List(true))

          test(m"A supplied compiler's session exposes its classfiles in memory"):
            given Scalac.Loading = supplied
            Scalac[3.8](Nil).on(classpath).session:
              val process = alpha.compile()
              process.complete()
              process.classfiles.defines(Classpath / "Alpha.class")
          . check(_ == true)

          test(m"A supplied compiler's session reports progress"):
            given Scalac.Loading = supplied
            Scalac[3.8](Nil).on(classpath).session:
              val process = alpha.compile()
              process.complete()

              var progressed: Int = 0

              process.updates.records.each:
                case Compiler.Process.Update.Progressed(_) => progressed += 1
                case Compiler.Process.Update.Noticed(_)    => ()

              progressed > 0
          . check(_ == true)

          test(m"A shared session has a front end"):
            given Scalac.Loading = Scalac.Loading.Shared
            Scalac[3.8](Nil).on(classpath).session:
              compilation.frontend.options
          . check(_ == Nil)

          test(m"A session has no front end unless its compiler is shared"):
            safely(Scalac[3.8](Nil).on(classpath).session(compilation.frontend.classpath)).absent
          . check(_ == true)

          test(m"A session in a classloader it is given has no front end"):
            given Scalac.Loading = supplied
            safely(Scalac[3.8](Nil).on(classpath).session(compilation.frontend.classpath)).absent
          . check(_ == true)

          // The compiler in two layers (#2975). A macro is compiled against one version of a
          // library, and the analysis against another; the session has the macro's on its
          // classpath. What the macro's expansion says and what the analysis says are each the
          // version it was compiled against, and the analysis is asked of a class the session
          // has compiled, which it can know only from the session's own compiler.
          def layers(): (Text, Text) =
            import codepages.utf8Codepage
            def apothecary(potion: Text): Map[Text, Text] =
              val source = t"package verona\nobject Apothecary:\n  def potion: String = \"$potion\"\n"
              Map(t"apothecary.scala" -> source)

            val friar =
              t"""|package verona
                  |import scala.quoted.*
                  |object Friar:
                  |  def remedy(using Quotes): Expr[String] = Expr(Apothecary.potion)
                  |""".s.stripMargin.tt

            val reader =
              t"""|package verona
                  |import dotty.tools.dotc.Compiler
                  |import dotty.tools.dotc.core.Contexts.Context
                  |import dotty.tools.dotc.core.Symbols
                  |@scala.annotation.experimental
                  |class Reader extends anthology.driver.Analysis:
                  |  def answer(compiler: Compiler, context: Context, request: Array[Byte]): Array[Byte] =
                  |    given Context = compiler.newRun(using context.fresh).runContext
                  |    val known = Symbols.getClassIfDefined(String(request, "UTF-8")).exists
                  |    (Apothecary.potion+":"+known).getBytes("UTF-8")
                  |""".s.stripMargin.tt

            val cell = t"object Cell:\n  inline def remedy: String = $${verona.Friar.remedy}\n"
            val juliet = t"class Juliet:\n  def drinks: String = Cell.remedy\n"

            // The class an analysis extends is compiled against from the suite's own JAR, and
            // found at run time in the compiler's classloader.
            val suite: List[Classpath.Entry.Directory | Classpath.Entry.Jar] =
              hellenism.ClassRef[anthology.driver.Analysis].classpathEntry match
                case jar: Classpath.Entry.Jar             => List(jar)
                case directory: Classpath.Entry.Directory => List(directory)
                case _                                    => Nil

            val compiler: List[Classpath.Entry.Directory | Classpath.Entry.Jar] =
              compilerClasspath.entries.flatMap:
                case jar: Classpath.Entry.Jar             => List(jar)
                case directory: Classpath.Entry.Directory => List(directory)
                case _                                    => Nil

            def scratch[result](use: (soundness.Path on Local) => result): result =
              temporaryDirectory[soundness.Path on Local].open[Scratch](Read & Write): handle ?=>
                use(handle.stem)

            def compiled(directory: soundness.Path on Local): Classpath.Entry.Directory =
              Classpath.Entry.Directory(t"${directory.encode}/")

            scratch: sleep =>
              scratch: poison =>
                scratch: macros =>
                  scratch: analysis =>
                    Scalac[3.8](Nil)(classpath)(apothecary(t"sleep"), sleep).complete()
                    Scalac[3.8](Nil)(classpath)(apothecary(t"poison"), poison).complete()

                    Scalac[3.8](Nil)(LocalClasspath((compiled(sleep) :: entries)*))
                      ( Map(t"friar.scala" -> friar), macros )
                    . complete()

                    val beside: List[Classpath.Entry.Directory | Classpath.Entry.Jar] =
                      compiled(poison) :: compiler + suite

                    Scalac[3.8](Nil)(LocalClasspath(beside*))
                      ( Map(t"reader.scala" -> reader), analysis )
                    . complete()

                    val layered: Scalac.Loading =
                      Scalac.Loading.layered
                        ( LocalClasspath(compiled(analysis), compiled(poison)), t"verona.Reader" )

                    val session = LocalClasspath((compiled(macros) :: compiled(sleep) :: entries)*)
                    val sources = Map(t"cell.scala" -> cell, t"juliet.scala" -> juliet)

                    def asked()(using Scalac.Loading): (Text, Text) =
                      Scalac[3.8](Nil).on(session).session:
                        val process = compilation.compile(sources)
                        process.complete()

                        val library =
                          LocalClasspath((compiled(sleep) :: entries)*).classloader(delegation)

                        val loader = process.classfiles.classloader(delegation, library)
                        val drinker = loader.java.loadClass("Juliet").nn
                        val juliet = drinker.getDeclaredConstructor().nn.newInstance()
                        val drunk = drinker.getMethod("drinks").nn.invoke(juliet)

                        (Universal.toString(drunk).tt, compilation.analyse(t"Juliet".in[Data]).utf8)

                    asked()(using layered)

          test(m"A layered compiler's macro and its analysis each have their own library"):
            layers()
          . check(_ == (t"sleep", t"poison:true"))

          test(m"A layered compiler rejects an analysis which is not on its classpath"):
            safely(Scalac.Loading.layered(classpath, t"verona.Reader")).absent
          . check(_ == true)

          test(m"A layered compiler rejects an entry which is no analysis"):
            safely(Scalac.Loading.layered(classpath, t"scala.Option")).absent
          . check(_ == true)

          test(m"A session whose compiler is not in layers has no analysis"):
            safely(Scalac[3.8](Nil).on(classpath).session(compilation.analyse(Data()))).absent
          . check(_ == true)

          // An interactive session (#2976): a compiler which is kept, and types a source
          // again as it is edited.
          val lear = t"package britain\nclass Lear:\n  def daughters: Int = 3\n"
          val heirs = t"package britain\nclass Lear:\n  def heirs: Int = 2\n"
          val fool = t"package britain\nobject Fool:\n  def counts: Int = Lear().daughters\n"
          val mistaken = t"package britain\nobject Fool:\n  def counts: Int = Lear().heirs\n"

          val play: Map[Text, Optional[Text]] =
            Map(t"lear.scala" -> lear, t"fool.scala" -> fool)

          // The files of the notices of a run which reported nothing.
          val clean: List[Text] = Nil

          def finished(outcome: Optional[Scalac.Interactive.Outcome]): List[Text] =
            outcome match
              case Scalac.Interactive.Outcome.Finished(notices) => notices.map(_.file)
              case _                                            => List(t"unfinished")

          test(m"An interactive session types a source against one it has not typed"):
            Scalac[3.8](Nil).on(classpath).interactive(play).session:
              finished(interaction.typecheck(t"fool.scala", fool))
          . check(_ == Nil)

          test(m"An interactive session reports an error in the source by its name"):
            Scalac[3.8](Nil).on(classpath).interactive(play).session:
              finished(interaction.typecheck(t"fool.scala", mistaken))
          . check(_ == List(t"fool.scala"))

          test(m"An interactive session types a source against another's last edit"):
            Scalac[3.8](Nil).on(classpath).interactive(play).session:
              val edited = finished(interaction.typecheck(t"lear.scala", heirs))
              (edited, finished(interaction.typecheck(t"fool.scala", mistaken)))
          . check(_ == (clean, clean))

          test(m"An interactive session under a supplied compiler types a source"):
            given Scalac.Loading = supplied

            Scalac[3.8](Nil).on(classpath).interactive(play).session:
              finished(interaction.typecheck(t"fool.scala", fool))
          . check(_ == Nil)

          test(m"An interactive session reads a source which is not open from disk"):
            val directory = Files.createTempDirectory("anthology-interactive").nn
            val file = directory.resolve("lear.scala").nn
            Files.writeString(file, lear.s)
            val name = Universal.toString(file).tt
            val module: Map[Text, Optional[Text]] = Map(name -> Unset, t"fool.scala" -> fool)

            try
              Scalac[3.8](Nil).on(classpath).interactive(module).session:
                val typed = finished(interaction.typecheck(t"fool.scala", fool))
                Files.writeString(file, heirs.s)
                val closed = finished(interaction.close(name))
                (typed, closed, finished(interaction.typecheck(t"fool.scala", fool)))
            finally
              Files.deleteIfExists(file)
              Files.deleteIfExists(directory)
          . check(_ == (clean, clean, List(t"fool.scala")))

          test(m"An interactive session parses a text without typing it"):
            Scalac[3.8](Nil).on(classpath).interactive(play).session:
              val unknown = interaction.parse(t"fool.scala", t"object Fool:\n  def counts = Kent\n")
              val unfinished = interaction.parse(t"fool.scala", t"object Fool:\n  def = 3\n")
              (unknown.map(_.file), unfinished.map(_.file))
          . check(_ == (clean, List(t"fool.scala")))

          test(m"Closing a source which is no file starts no run"):
            Scalac[3.8](Nil).on(classpath).interactive(play).session:
              interaction.typecheck(t"fool.scala", fool)
              interaction.close(t"fool.scala").absent
          . check(_ == true)

          test(m"A canceller with no run to stop says so"):
            Scalac[3.8](Nil).on(classpath).interactive(play).session:
              interaction.canceller.cancel()
          . check(_ == false)

          test(m"An interactive session whose compiler is not shared has no driver"):
            safely:
              Scalac[3.8](Nil).on(classpath).interactive(play).session:
                interaction.driver.version.tt

            . absent
          . check(_ == true)

          // The run is held between the parser and the typer, where a replacement is asked for,
          // until it has been cancelled: so it is known to be in progress when it is, and to
          // stop before it types.
          test(m"A run cancelled from another thread keeps nothing and leaves the last tree"):
            given Scalac.Loading = Scalac.Loading.Shared

            Scalac[3.8](Nil).on(classpath).interactive(play).session:
              val driver = interaction.driver
              val canceller = interaction.canceller
              interaction.typecheck(t"fool.scala", fool)
              val reached = java.util.concurrent.CountDownLatch(1)
              val cancelled = java.util.concurrent.CountDownLatch(1)
              val stopped = java.util.concurrent.atomic.AtomicBoolean(false)

              val stop: Runnable = () =>
                reached.await()
                stopped.set(canceller.cancel())
                cancelled.countDown()

              val other = Thread(stop)
              other.start()

              val outcome = driver.typecheck("fool.scala", mistaken.s, (tree, context) =>
                reached.countDown()
                cancelled.await()
                tree)

              other.join()
              val kept = driver.unit("fool.scala").nn.source.textContent.tt
              (stopped.get, Universal.toString(outcome).tt, kept)
          . check(_ == (true, t"Cancelled", fool))

          test(m"A replacement is typed in place of the tree which was parsed"):
            given Scalac.Loading = Scalac.Loading.Shared

            Scalac[3.8](Nil).on(classpath).interactive(play).session:
              val driver = interaction.driver
              val mended = driver.parse("fool.scala", fool.s).tree
              val outcome = driver.typecheck("fool.scala", mistaken.s, (tree, context) => mended)
              Universal.toString(outcome).tt
          . check(_ == t"Finished(List())")

          test(m"A tree is typed at a place in a source, with what is in scope there"):
            given Scalac.Loading = Scalac.Loading.Shared

            Scalac[3.8](Nil).on(classpath).interactive(play).session:
              val driver = interaction.driver
              interaction.typecheck(t"fool.scala", fool)
              val text = "counts + Lear().daughters > 3"
              val expression = driver.parse("fool.scala", text, 0, text.length).statements.head
              val place = fool.s.indexOf("Lear()")

              driver.ask: driver =>
                val typed = driver.typecheck("fool.scala", place, expression, null).nn
                val context = typed.context
                typed.tree.tpe.widen(using context).show(using context).tt
          . check(_ == t"Boolean")

          // The module's sources are read in outline when the compiler first asks which
          // packages they define, and one which does not parse is the ordinary case (#2991).
          test(m"An interactive session prints nothing of a source which does not parse"):
            given Scalac.Loading = Scalac.Loading.Shared
            // An outline skips the bodies of definitions, so the error is in what it reads.
            val kent = t"package britain\nclass (\n"

            val broken: Map[Text, Optional[Text]] =
              Map(t"lear.scala" -> lear, t"fool.scala" -> fool, t"kent.scala" -> kent)

            val printed = java.io.ByteArrayOutputStream()
            val stream = java.io.PrintStream(printed, true, "UTF-8")
            val standard = java.lang.System.err

            try
              java.lang.System.setErr(stream)

              // A run which reaches the source reports its errors as that source's notices.
              scala.Console.withErr(stream):
                Scalac[3.8](Nil).on(classpath).interactive(broken).session:
                  interaction.typecheck(t"fool.scala", fool)

            finally java.lang.System.setErr(standard)

            String(printed.toByteArray, "UTF-8").tt
          . check(_ == t"")

          // The compiler remembers each source a position was asked for in, with its text, in
          // a base which the parser has to itself and no run ever empties (#2992).
          test(m"A text which was parsed is let go once the next has been parsed"):
            given Scalac.Loading = Scalac.Loading.Shared

            Scalac[3.8](Nil).on(classpath).interactive(play).session:
              val driver = interaction.driver

              def parsed(text: Text): java.lang.ref.WeakReference[AnyRef] =
                val parsed = driver.parse("fool.scala", text.s)
                parsed.diagnostics.foreach(_.pos.line)
                parsed.tree.sourcePos(using parsed.context).line
                java.lang.ref.WeakReference(parsed.source)

              // The last text which had errors is held by what reported them, until the next.
              val early = parsed(t"object Fool:\n  def = 3\n")
              parsed(t"object Fool:\n  def = 4\n")

              (0 until 40).to(List).exists: attempt =>
                java.lang.System.gc()
                Thread.sleep(50)
                early.get == null
          . check(_ == true)

          // A session which is opened `pickled` goes on past the typer, as a compilation
          // does, as far as its pickler (#2990), and has the TASTy of what it typed.
          val tastyMagic: Text = t"5ca1ab1f"

          def hexadecimal(data: Data): Text =
            import alphabets.hexLowerCase
            data.serialize[Hex]

          val traits: List[Scalac.Option[3.8]] =
            List
              ( scalacOptions.experimental,
                Scalac.Option[3.8](t"-language:experimental.inlineTraits") )

          val throne =
            t"package britain\ninline trait Throne[rank]:\n  def held(value: rank): rank = value\n"

          val regan = t"package britain\nfinal class Regan extends Throne[Int]\n"

          val court: Map[Text, Optional[Text]] =
            Map(t"throne.scala" -> throne, t"regan.scala" -> regan)

          // What a compilation of the sources writes as the TASTy of the class `name`. A
          // session knows a source by its whole path, which is in its TASTy, so the
          // compilation is given the sources by the same.
          def compiled
            ( options:   List[Scalac.Option[3.8]],
              classpath: LocalClasspath,
              sources:   Map[Text, Text],
              name:      Text )
          :   Text =

            val located: Map[Text, Text] = Map.build: map =>
              sources.to[List].each: (name, text) =>
                map(Universal.toString(Paths.get(name.s).nn.toAbsolutePath).tt) = text

            temporaryDirectory[soundness.Path on Local].open[Scratch](Read & Write): handle ?=>
              val out: soundness.Path on Local = handle.stem
              Scalac[3.8](options)(classpath)(located, out).complete()
              val file = Paths.get(t"${out.encode}/${name.sub(t".", t"/")}.tasty".s).nn
              hexadecimal(ScalacChannel.bytes(Files.readAllBytes(file).nn))

          test(m"A session which pickles has the TASTy of each class a source defines"):
            val both = t"${fool}class Kent\n"

            Scalac[3.8](Nil).on(classpath).interactive(play).pickled.session:
              interaction.typecheck(t"fool.scala", both)

              interaction.tasty(t"fool.scala").let: classes =>
                val magics = List(t"britain.Fool", t"britain.Kent").map: name =>
                  classes.at(name).let(hexadecimal(_).keep(8))

                (classes.size, magics)

          . check(_ == (2, List(tastyMagic, tastyMagic)))

          test(m"A session's TASTy of a source is what a compilation writes of it"):
            val whole =
              compiled
                ( Nil,
                  classpath,
                  Map(t"lear.scala" -> lear, t"fool.scala" -> fool),
                  t"britain.Fool" )

            Scalac[3.8](Nil).on(classpath).interactive(play).pickled.session:
              interaction.typecheck(t"fool.scala", fool)
              val classes = interaction.tasty(t"fool.scala")
              classes.let(_.at(t"britain.Fool")).let(hexadecimal(_)) == whole

          . check(_ == true)

          test(m"A session has no TASTy of a source which no run has finished for"):
            Scalac[3.8](Nil).on(classpath).interactive(play).pickled.session:
              interaction.typecheck(t"fool.scala", fool)
              interaction.tasty(t"lear.scala").absent

          . check(_ == true)

          test(m"A run which reports an error pickles nothing"):
            Scalac[3.8](Nil).on(classpath).interactive(play).pickled.session:
              interaction.typecheck(t"fool.scala", mistaken)
              interaction.tasty(t"fool.scala").let(_.size)

          . check(_ == 0)

          test(m"A session which was not opened to pickle has no TASTy"):
            Scalac[3.8](Nil).on(classpath).interactive(play).session:
              interaction.typecheck(t"fool.scala", fool)
              interaction.tasty(t"fool.scala").let(_.size)

          . check(_ == 0)

          // A class which extends an inline trait has the trait's members copied into it,
          // by a phase which a kept compiler could run only once (propensive/proscala#179).
          test(m"A class of an inline trait is pickled alike by each of three runs"):
            temporaryDirectory[soundness.Path on Local].open[Scratch](Read & Write): handle ?=>
              val out: soundness.Path on Local = handle.stem
              Scalac[3.8](traits)(classpath)(Map(t"throne.scala" -> throne), out).complete()
              val thrones = Classpath.Entry.Directory(t"${out.encode}/")
              val crowned = LocalClasspath((thrones :: entries)*)
              val whole = compiled(traits, crowned, Map(t"regan.scala" -> regan), t"britain.Regan")

              val alone: Map[Text, Optional[Text]] = Map(t"regan.scala" -> regan)

              Scalac[3.8](traits).on(crowned).interactive(alone).pickled.session:
                List(1, 2, 3).map: run =>
                  interaction.typecheck(t"regan.scala", regan)
                  val classes = interaction.tasty(t"regan.scala")
                  classes.let(_.at(t"britain.Regan")).let(hexadecimal(_)) == whole

          . check(_ == List(true, true, true))

          // The trait's members are copied from its tree, which the session has of a source
          // of the module only once it has typed it.
          test(m"A class of an inline trait of the module has its members once that is typed"):
            val whole =
              compiled
                ( traits,
                  classpath,
                  Map(t"throne.scala" -> throne, t"regan.scala" -> regan),
                  t"britain.Regan" )

            Scalac[3.8](traits).on(classpath).interactive(court).pickled.session:
              interaction.typecheck(t"throne.scala", throne)
              interaction.typecheck(t"regan.scala", regan)
              val classes = interaction.tasty(t"regan.scala")
              classes.let(_.at(t"britain.Regan")).let(hexadecimal(_)) == whole

          . check(_ == true)

          // An analysis of a compiler in layers answers for an interactive session too: it is
          // asked which sources the session has typed, and gives the tree to type in place of
          // one which does not compile. It is also sent requests it does not answer, and says
          // of them, and of the session's opening, what it was not asked (#2993).
          def studied(): (List[Text], Text, Text, List[Text]) =
            import codepages.utf8Codepage

            val reader =
              t"""|package verona
                  |import dotty.tools.dotc.ast.untpd
                  |import dotty.tools.dotc.core.Contexts.Context
                  |@scala.annotation.experimental
                  |class Scholar extends anthology.driver.Analysis:
                  |  def answer(compiler: dotty.tools.dotc.Compiler, context: Context, request: Array[Byte])
                  |  :   Array[Byte] =
                  |    request
                  |  override def ask(session: anthology.driver.Interactive, request: Array[Byte])
                  |  :   Array[Byte] =
                  |    val typed = session.tree(String(request, "UTF-8")) != null
                  |    (if typed then "typed" else "untyped").getBytes("UTF-8")
                  |  override def opened(session: anthology.driver.Interactive): Unit =
                  |    session.tell("opened".getBytes("UTF-8"))
                  |  override def post(session: anthology.driver.Interactive, request: Array[Byte])
                  |  :   Unit =
                  |    session.later: session =>
                  |      val typed = session.tree(String(request, "UTF-8")) != null
                  |      session.tell((if typed then "typed later" else "untyped later").getBytes("UTF-8"))
                  |  override def replace(name: String, tree: untpd.Tree)(using Context): untpd.Tree =
                  |    if name == "fool.scala" then untpd.EmptyTree else tree
                  |""".s.stripMargin.tt

            val suite: List[Classpath.Entry.Directory | Classpath.Entry.Jar] =
              hellenism.ClassRef[anthology.driver.Analysis].classpathEntry match
                case jar: Classpath.Entry.Jar             => List(jar)
                case directory: Classpath.Entry.Directory => List(directory)
                case _                                    => Nil

            val compiler: List[Classpath.Entry.Directory | Classpath.Entry.Jar] =
              compilerClasspath.entries.flatMap:
                case jar: Classpath.Entry.Jar             => List(jar)
                case directory: Classpath.Entry.Directory => List(directory)
                case _                                    => Nil

            temporaryDirectory[soundness.Path on Local].open[Scratch](Read & Write): handle ?=>
              val analysis = handle.stem

              Scalac[3.8](Nil)(LocalClasspath((compiler + suite)*))
                ( Map(t"scholar.scala" -> reader), analysis )
              . complete()

              val layered: Scalac.Loading =
                Scalac.Loading.layered
                  ( LocalClasspath(Classpath.Entry.Directory(t"${analysis.encode}/")),
                    t"verona.Scholar" )

              // What the analysis tells is put where this thread can wait for it.
              val told = java.util.concurrent.LinkedBlockingQueue[Data]()

              def asked()(using Scalac.Loading): (List[Text], Text, Text, List[Text]) =
                Scalac[3.8](Nil).on(classpath).interactive(play, told.put(_)).session:
                  interaction.poster.post(t"fool.scala".in[Data])
                  val replaced = finished(interaction.typecheck(t"fool.scala", mistaken))
                  val fool = interaction.analyse(t"fool.scala".in[Data]).utf8
                  val lear = interaction.analyse(t"lear.scala".in[Data]).utf8
                  interaction.poster.post(t"fool.scala".in[Data])

                  val heard: List[Text] = (0 until 3).to(List).map: index =>
                    Optional(told.poll(20, java.util.concurrent.TimeUnit.SECONDS)).lay(t"nothing")(_.utf8)

                  (replaced, fool, lear, heard)

              asked()(using layered)

          test(m"A layered compiler's analysis answers for a session, and speaks unasked"):
            studied()
          . check: result =>
              result ==
                ( clean,
                  t"typed",
                  t"untyped",
                  List(t"opened", t"untyped later", t"typed later") )

    // The native counterpart—compile with the Scala Native plugin, link with clang, and run the
    // binary—which runs only when the plugin and runtime JARs are cached and clang is present.
    nativeSetup().let: (plugin, classpath) =>
      supervise:
        given NirPlugin = plugin
        temporaryDirectory[soundness.Path on Local].open[Scratch](Read & Write): handle ?=>
          val out: soundness.Path on Local = handle.stem

          val process =
            Scalac[3.8](Nil).targeting[Universe.Nir]
              (classpath)(Map(t"hello.scala" -> source), out)

          test(m"A native compilation succeeds"):
            process.complete()
          . check(_ == Compiler.Result.Success)

          test(m"A native compilation emits nir"):
            Files.list(Paths.get(out.encode.s)).nn.iterator.nn.asScala
            . exists { file => Universal.toString(file.getFileName.nn).endsWith(".nir") }
          . check(_ == true)

          safely(nativeEdges()).let: edges =>
            temporaryDirectory[soundness.Path on Local].open[Scratch](Read & Write): handle ?=>
              val linked: soundness.Path on Local = handle.stem

              test(m"Linking natively produces a runnable binary"):
                val host =
                  Triple.host.or(panic(m"the host triple always resolves on a supported platform"))

                Toolchain(edges).produce
                  ( Deliverable.Emission(out, classpath),
                    Universe.Nir,
                    Artifact.Binary(host),
                    linked,
                    Nil,
                    List(EntryPoint(Fqcn(t"Main"))) )
                . pipe: artifact =>
                    mute[Exec.Event](sh"$artifact".exec[Text]()).trim
              . check(_ == t"hello")

    // `Kotlinc` itself is not constructed here: linking it resolves the compiler classes, which
    // are a compile-only dependency, so the options are checked through the flags they carry.
    test(m"Kotlinc options carry their command-line flags"):
      List(kotlincOptions.warnings.asErrors, kotlincOptions.jvmTarget(17)).flatMap(_.flags)
    . assert(_ == List(t"-Werror", t"-jvm-target", t"17"))

    test(m"A Kotlin 2 option does not apply to a Kotlin 1.9 compiler"):
      demilitarize:
        Kotlinc[1.9](List(kotlincOptions.warnings.extra))
    . assert(!_.nil)

    // An end-to-end Kotlin compilation, which runs only where the compiler it drives is on the
    // classpath. It is a compile-only dependency of the `kotlin` component — the caller supplies
    // the compiler, as with `Scalac` — so this suite skips these tests rather than carrying
    // 28,000 classfiles into every assembly built from it.
    kotlinToolchain().let: stdlib =>
      supervise:
        val classpath = LocalClasspath(List(Classpath.Entry.Jar(stdlib))*)
        temporaryDirectory[soundness.Path on Local].open[Scratch](Read & Write): handle ?=>
          val out: soundness.Path on Local = handle.stem

          val greeting: Text =
            t"""|package demo
                |
                |fun greet(): String = "hello"
                |""".s.stripMargin.tt

          val process = Kotlinc[2.4](Nil)(classpath)(Map(t"demo/Greeting.kt" -> greeting), out)

          test(m"A Kotlin compilation succeeds"):
            process.complete()
          . check(_ == Compiler.Result.Success)

          test(m"A Kotlin compilation emits classfiles"):
            Files.list(Paths.get(out.encode.s, "demo")).nn.iterator.nn.asScala
            . exists { file => Universal.toString(file.getFileName.nn) == "GreetingKt.class" }
          . check(_ == true)

          val broken: Text =
            t"""|package demo
                |
                |fun broken(): Int = "not an integer"
                |""".s.stripMargin.tt

          temporaryDirectory[soundness.Path on Local].open[Scratch](Read & Write): handle ?=>
            val out2: soundness.Path on Local = handle.stem
            val failing = Kotlinc[2.4](Nil)(classpath)(Map(t"demo/Broken.kt" -> broken), out2)

            test(m"A Kotlin compilation with a type error fails"):
              failing.complete()
            . check(_ == Compiler.Result.Failure)

            test(m"A Kotlin error is counted"):
              failing.errors
            . assert(_ > 0)

            test(m"A Kotlin notice names the source it was given"):
              failing.notices.map(_.file).to[List]
            . assert(_ == List(t"demo/Broken.kt"))

  // Locates the Kotlin standard library on this suite's classpath, when the Kotlin compiler is
  // there to be driven. The compiler never implies the standard library, so a compilation must be
  // given it explicitly.
  def kotlinToolchain(): Optional[Text] =
    val compiler =
      try Class.forName("org.jetbrains.kotlin.cli.jvm.K2JVMCompiler") != null
      catch case _: ClassNotFoundException => false

    if !compiler then Unset else
      LocalClasspath.of(Classloader[Tests.type])()
      . cut(java.io.File.pathSeparator.nn.tt)
      . filter(_.contains(t"kotlin-stdlib"))
      . head

  // Locates the cached `lib` directory of the proscala release whose compiler this suite embeds,
  // which carries the fork standard library and the Scala.js runtime JARs; the compiler's own
  // version names the directory. Any other release's library mixes versions: the newest by name
  // sorts `3.9.1` after `3.10.0`, and 3.10's compiler crashes on 3.9's TASTy.
  def proscalaLibrary(): Optional[JnfPath] =
    val home = java.lang.System.getProperty("user.home").nn
    val lib = Paths.get(home, ".cache", "soundness", "proscala", Scalac.version.s, "lib").nn
    if Files.exists(lib.resolve("scala3-library.jar")) then lib else Unset

  // The compiler this suite embeds as jars of its own, with the libraries it needs and nothing
  // else: what a tool gives a classloader for the compiler to run in. They are found in
  // Coursier's cache, where the build which compiled this suite put them: the compiler's by
  // its version, in its release, and each of the rest by the newest version there.
  def compilerClasspath(): Optional[LocalClasspath] =
    val home = java.lang.System.getProperty("user.home").nn
    val version = Scalac.version.s
    val release = version.substring(version.lastIndexOf("-pro-") + 5).nn

    val caches: List[JnfPath] =
      Optional(java.lang.System.getenv("COURSIER_CACHE")).let(Paths.get(_).nn).lay(Nil)(List(_)) +
        List
          ( Paths.get(home, "Library", "Caches", "Coursier", "v1").nn,
            Paths.get(home, ".cache", "coursier", "v1").nn )

    val own: List[String] =
      List("scala-library", "proscala-library_3", "scala3-compiler_3", "scala3-interfaces", "tasty-core_3")

    val rest: List[String] =
      List
        ( "org/ow2/asm/asm", "org/ow2/asm/asm-tree", "org/ow2/asm/asm-analysis",
          "org/ow2/asm/asm-commons", "org/ow2/asm/asm-util", "org/scala-sbt/compiler-interface",
          "org/scala-sbt/util-interface" )

    def later(left: JnfPath, right: JnfPath): Boolean =
      import java.lang.module.ModuleDescriptor.Version
      val leftVersion = Version.parse(Universal.toString(left.getFileName)).nn
      leftVersion.compareTo(Version.parse(Universal.toString(right.getFileName)).nn) > 0

    def newest(directory: JnfPath): Optional[JnfPath] =
      if !Files.isDirectory(directory) then Unset else
        val versions = Files.list(directory).nn.iterator.nn.asScala.toList.filter(Files.isDirectory(_))

        versions.reduceOption { (left, right) => if later(left, right) then left else right } match
          case Some(version) =>
            val name = Universal.toString(directory.getFileName)+"-"+Universal.toString(version.getFileName)
            Optional(version.resolve(name+".jar").nn).let { jar => if Files.exists(jar) then jar else Unset }

          case None =>
            Unset

    caches.seek(Files.isDirectory(_)).let: cache =>
      val releases =
        cache.resolve("https/github.com/propensive/proscala/releases/download").nn.resolve(release).nn

      val central = cache.resolve("https/repo1.maven.org/maven2").nn

      val jars: List[Optional[JnfPath]] =
        own.map { name => releases.resolve(name+"-"+version+".jar").nn }
        . map { jar => if Files.exists(jar) then jar else Unset }
        + rest.map { path => newest(central.resolve(path).nn) }

      val found: List[Classpath.Entry.Jar] = jars.bind: jar =>
        jar.lay(Nil) { jar => List(Classpath.Entry.Jar(Universal.toString(jar).tt)) }

      if jars.exists(_.absent) then Unset else LocalClasspath(found*)

  // Yields the runtime JARs a portable compilation needs as a classpath, when cached.
  def sjsClasspath(): Optional[LocalClasspath] =
    val fixed: List[Text] =
      List
        ( t"scala-library.jar",
          t"scala3-library.jar",
          t"scala3-library_sjs1.jar",
          t"scalajs-scalalib_2.13.jar" )

    proscalaLibrary().let: lib =>
      def contents = Files.list(lib).nn.iterator.nn.asScala

      def holds(prefix: String): Boolean =
        contents.exists { jar => Universal.toString(jar.getFileName.nn).startsWith(prefix) }

      val complete =
        fixed.all { name => Files.exists(lib.resolve(name.s)) }
        && holds("scalajs-javalib")
        && holds("scalajs-library_2.13")

      if !complete then Unset else
        val globbed = Files.list(lib).nn.iterator.nn.asScala.to(scala.List).filter: jar =>
          val name = Universal.toString(jar.getFileName.nn)
          name.startsWith("scalajs-javalib") || name.startsWith("scalajs-library_2.13")

        val jars = fixed.stdlib.map { name => lib.resolve(name.s).nn } ++ globbed
        LocalClasspath(jars.map { jar => Classpath.Entry.Jar(Universal.toString(jar).tt) }*)

  // Yields the Scala Native compiler plugin and the runtime JARs a native compilation needs
  // (from the coursier cache, alongside the fork standard library), when all are present.
  def nativeSetup(): Optional[(NirPlugin, LocalClasspath)] =
    val home = java.lang.System.getProperty("user.home").nn

    val caches =
      List
        ( Paths.get(home, "Library", "Caches", "Coursier", "v1").nn,
          Paths.get(home, ".cache", "coursier", "v1").nn )

    // The Scala version the stock Native artifacts are published for, as `build.mill`'s
    // `scalaNativeScalaVersion` chooses it for the embedded compiler's stream: the 3.10 stream's
    // release, and for the 3.9 stream, whose compiler is a `-dev` build with no artifacts of its
    // own, the last published candidate.
    val base: Text = if Scalac.version.s.startsWith("3.10") then t"3.10.0" else t"3.9.0-RC3"

    val artifacts: List[Text] =
      List
        ( t"nscplugin_$base/0.5.12/nscplugin_$base-0.5.12.jar",
          t"scala3lib_native0.5_3/$base%2B0.5.12/scala3lib_native0.5_3-$base%2B0.5.12.jar",
          t"scalalib_native0.5_3/$base%2B0.5.12/scalalib_native0.5_3-$base%2B0.5.12.jar",
          t"javalib_native0.5_3/0.5.12/javalib_native0.5_3-0.5.12.jar",
          t"auxlib_native0.5_3/0.5.12/auxlib_native0.5_3-0.5.12.jar",
          t"clib_native0.5_3/0.5.12/clib_native0.5_3-0.5.12.jar",
          t"posixlib_native0.5_3/0.5.12/posixlib_native0.5_3-0.5.12.jar",
          t"nativelib_native0.5_3/0.5.12/nativelib_native0.5_3-0.5.12.jar" )

    proscalaLibrary().let: proscala =>
      caches
      . map(_.resolve("https/repo1.maven.org/maven2/org/scala-native").nn)
      . seek { base => artifacts.all { jar => Files.exists(base.resolve(jar.s)) } }
      . let: base =>
          val jars = artifacts.stdlib.map { jar => base.resolve(jar.s).nn }
          val stdlib = scala.collection.immutable.List("scala-library.jar", "scala3-library.jar").map(proscala.resolve(_).nn)
          val plugin = unsafely(Universal.toString(jars.head).tt.as[soundness.Path on Local])

          val classpath =
            LocalClasspath
              ( (jars.tail ++ stdlib).map { jar =>
                  Classpath.Entry.Jar(Universal.toString(jar).tt) }* )

          (NirPlugin(plugin), classpath)
