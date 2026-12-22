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
package degustation

import java.nio.file.{Files, Paths}

import scala.jdk.CollectionConverters.IteratorHasAsScala

import soundness.*
import proscenium.dysasymptotics.linearSize // the suites read list sizes; the cost is irrelevant here
import galilei.Local.pathOnLocal

import alphabets.hexLowerCase
import logging.silentLogging
import probates.cancelProbate
import strategies.throwUnsafely
import systems.javaBaseSystem
import temporaryDirectories.systemTemporaryDirectory
import filesystemBackends.javaBaseFilesystem
import threads.platformThreads

object Tests extends Suite("atoms", m"Degustation Tests"):

  // The cached `lib` directory of the proscala release whose compiler this suite embeds, named
  // by the compiler's own version: any other release's library would mix versions (the newest
  // by name sorts `3.9.1` after `3.10.0`).
  def proscalaLibrary(): Optional[java.nio.file.Path] =
    val home = java.lang.System.getProperty("user.home").nn
    val lib = Paths.get(home, ".cache", "soundness", "proscala", Scalac.version.s, "lib").nn
    if Files.exists(lib.resolve("scala3-library.jar")) then lib else Unset

  val fixture: Text =
    t"""|package fixture
        |
        |trait Openish:
        |  def abstractOne: Int
        |  def concrete: Int = 1
        |
        |sealed trait Choice
        |case class Alpha(x: Int) extends Choice
        |object Beta extends Choice
        |
        |class Overloads:
        |  def f(x: Int): Int = x
        |  def f(x: String): String = x
        |  private def hidden: Int = 0
        |
        |object Tops:
        |  val value: Int = 3
        |
        |inline def double(n: Int): Int = n * 2
        |""".s.stripMargin.tt

  def run(): Unit = proscalaLibrary().let: lib =>
    val jars = scala.List("scala-library.jar", "scala3-library.jar").map(lib.resolve(_).nn)
    val classpath =
      LocalClasspath(jars.map { jar => Classpath.Entry.Jar(Universal.toString(jar).tt) }*)
    val libraryPaths = jars.map { jar => Text(Universal.toString(jar)) }

    // The fixture is compiled into a scratch directory that lives only as long as the loan, so
    // whatever reads the TASTy files does so inside `use`; only the result escapes.
    def compileWith[result]
        (source: Text, deps: LocalClasspath, libs: scala.List[Text], sjs: Boolean)
        (use: (List[Text], List[Text]) => result)
    :   result =

      supervise:
        temporaryDirectory[soundness.Path on Local].open[Scratch](Read & Write): handle ?=>
          val out: soundness.Path on Local = handle.stem

          val process =
            if sjs then
              Scalac[3.9](List()).targeting[Toolchain.Universe.Sjsir]
                (deps)(Map(t"fixture.scala" -> source), out)
            else Scalac[3.9](List())(deps)(Map(t"fixture.scala" -> source), out)

          process.complete()

          val tastyFiles = Files.walk(Paths.get(out.encode.s)).nn.iterator.nn.asScala
            . to(scala.List)
            . filter { path => Universal.toString(path).endsWith(".tasty") }
            . map { path => Text(Universal.toString(path)) }

          use(List.from(tastyFiles), List.from((Text(out.encode.s) :: libs)))

    // A value whose type is a type parameter bounded by an intersection: its members are those
    // of the intersection's parts, and a selection on an application of one — `!(a == b)`,
    // `!x.isInstanceOf[T]` — needs the type the application has.
    val intersectionFixture: Text =
      t"""|package verona
          |
          |trait Montague:
          |  type Heir
          |  def sword: Int = 1
          |
          |trait Capulet
          |
          |class Feud[house <: Montague & Capulet](val romeo: house):
          |  inline def drawn: Boolean = !(romeo.sword == 2)
          |  inline def kin: Boolean = !romeo.isInstanceOf[Capulet]
          |  inline def twin: Boolean = !(romeo == romeo)
          |  def heir(juliet: romeo.Heir): romeo.Heir = juliet
          |""".s.stripMargin.tt

    // `Matches` is abstract and higher-kinded, bounded by `[S, R] =>> Boolean`: its application
    // is a `Boolean`, which is where `unary_!` is found.
    val higherKindedFixture: Text =
      t"""|package navarre
          |
          |import scala.compiletime.constValue
          |import scala.compiletime.ops.string.Matches
          |
          |inline def oath[vow <: String]: Boolean = !constValue[Matches[vow, "[a-z]+"]]
          |""".s.stripMargin.tt

    // A type member which only an opaque type's refinement declares, selected on a value of it.
    val opaqueFixture: Text =
      t"""|package elsinore
          |
          |opaque type Ghost <: AnyRef & Matchable = AnyRef & Matchable
          |opaque type Hamlet <: Ghost { type Crown } = Ghost { type Crown }
          |
          |def avenge(prince: Hamlet)(crown: prince.Crown): prince.Crown = crown
          |inline def haunt(prince: Hamlet)(crown: prince.Crown): prince.Crown =
          |  avenge(prince)(crown)
          |""".s.stripMargin.tt

    // A Java method's `Object` parameters have the compiler's own `<FromJavaObject>` as their
    // type, which is in no file.
    val javaObjectFixture: Text =
      t"""|package illyria
          |
          |inline def herald(viola: Int, orsino: String): String =
          |  java.lang.String.format("%d %s", viola, orsino)
          |""".s.stripMargin.tt

    val throwFixture: Text =
      t"""|package dunsinane
          |
          |inline def defy(macbeth: Int): Int =
          |  if macbeth > 0 then macbeth else throw new IllegalStateException("Birnam")
          |""".s.stripMargin.tt

    // An anonymous class with a type member, a value and a method, and a named local class with
    // a type parameter and a constructor parameter.
    val localClassFixture: Text =
      t"""|package arden
          |
          |trait Forester:
          |  type Glade
          |  def hunt(deer: Int): Int
          |
          |inline def jaques(stags: Int): Forester = new Forester:
          |  type Glade = Int
          |  val herd: Int = stags
          |  def hunt(deer: Int): Int = deer + herd
          |
          |inline def touchstone(wit: Int): Int =
          |  class Motley[fool](val jest: fool):
          |    def quip: fool = jest
          |
          |  new Motley[Int](wit).quip
          |""".s.stripMargin.tt

    // `portia(1)` is a `Tuple.Elem[portia.type, 1]`, a match type which reduces to `Int`, and
    // only there is `unary_-` found.
    val matchTypeFixture: Text =
      t"""|package belmont
          |
          |inline def casket(portia: (String, Int)): Int = -portia(1)
          |inline def suitor(bassanio: (String, Int, Long)): Long = -bassanio(2)
          |""".s.stripMargin.tt

    // `Redirect.Type` is selected on the statics of `Redirect`, itself among `ProcessBuilder`'s.
    val nestedJavaFixture: Text =
      t"""|package athens
          |
          |def puck(oberon: java.lang.ProcessBuilder.Redirect.Type): Int = 1
          |inline def titania(oberon: java.lang.ProcessBuilder.Redirect.Type): Int = puck(oberon)
          |""".s.stripMargin.tt

    // Two overloads which erase alike, as `@targetName` allows, and a reference to each.
    val targetNameFixture: Text =
      t"""|package agincourt
          |
          |import scala.annotation.targetName
          |
          |class Harry:
          |  def rally(men: List[Int]): Int = men.length
          |
          |  @targetName("rallyArchers")
          |  def rally(men: List[String]): Int = men.length
          |
          |  @targetName("breach")
          |  def breach(walls: Int): Int = walls
          |
          |inline def onceMore(harry: Harry): Int = harry.rally(List(1, 2))
          |inline def untoTheBreach(harry: Harry): Int = harry.rally(List("York"))
          |""".s.stripMargin.tt

    def atomize(source: Text): scala.List[ScalaAtom] =
      compileWith(source, classpath, libraryPaths, false): (tastyFiles, classpath0) =>
        Inspection.atomize(tastyFiles, classpath0).stdlib

    def listing(source: Text): scala.List[(Text, Text)] =
      atomize(source)
      . map { atom => (atom.key, atom.encoding.serialize[Hex]) }
      . sortBy(_(0).s)

    // The same source atomized by the compiler-driven oracle (`tasty/1`'s reference
    // implementation), for the differential tests: key, class, encoding and references.
    def oracleListing(source: Text): scala.List[(Text, Boolean, Text, List[Text])] =
      compileWith(source, classpath, libraryPaths, false): (tastyFiles, classpath0) =>
        degustation.Oracle.atomize(tastyFiles, classpath0).stdlib
        . map { atom => (atom.key, atom.replaceable, atom.encoding.serialize[Hex], atom.references.map(Universal.toString(_).tt)) }
        . sortBy(_(0).s)

    def fullListing(source: Text): scala.List[(Text, Boolean, Text, List[Text])] =
      atomize(source)
      . map { atom => (atom.key, atom.replaceable, atom.encoding.serialize[Hex], atom.references.map(Universal.toString(_).tt)) }
      . sortBy(_(0).s)

    lazy val baseline = listing(fixture)
    lazy val keys = baseline.map(_(0).s).toSet

    test(m"the fixture yields a nonempty atom listing"):
      baseline.size
    . assert(_ > 0)

    test(m"overloads yield distinct keys"):
      keys.count(_.startsWith("fixture.Overloads.f("))
    . assert(_ == 2)

    test(m"private members are not API"):
      keys.exists(_.contains("hidden"))
    . assert(!_)

    test(m"qualified-private members are conservatively API"):
      val qualified = listing(t"""|package fixture
          |
          |class Scoped:
          |  private[fixture] def limited: Int = 0
          |  private def hidden: Int = 0
          |""".s.stripMargin.tt)

      (qualified.exists(_(0).s.contains("limited")), qualified.exists(_(0).s.contains("hidden")))
    . assert(_ == (true, false))

    test(m"an export forwarder atomizes as its hand-written equivalent"):
      val exported = listing(t"""|package fixture
          |
          |object Impl:
          |  def value: Int = 3
          |
          |object Front:
          |  export Impl.value
          |""".s.stripMargin.tt)

      val written = listing(t"""|package fixture
          |
          |object Impl:
          |  def value: Int = 3
          |
          |object Front:
          |  final def value: Int = Impl.value
          |""".s.stripMargin.tt)

      exported == written
    . assert(identity)

    test(m"an inline definition yields a replaceable atom"):
      keys.exists { key => key.startsWith("fixture.double(") && key.endsWith("[inline]") }
    . assert(identity)

    test(m"top-level definitions are keyed by package, not carrier"):
      keys.exists(_.startsWith("fixture.double("))
    . assert(identity)

    test(m"recompilation yields an identical listing"):
      listing(fixture) == baseline
    . assert(identity)

    test(m"declaration order does not affect the listing"):
      val reordered: Text =
        t"""|package fixture
            |
            |inline def double(n: Int): Int = n * 2
            |
            |object Tops:
            |  val value: Int = 3
            |
            |class Overloads:
            |  private def hidden: Int = 0
            |  def f(x: String): String = x
            |  def f(x: Int): Int = x
            |
            |sealed trait Choice
            |case class Alpha(x: Int) extends Choice
            |object Beta extends Choice
            |
            |trait Openish:
            |  def concrete: Int = 1
            |  def abstractOne: Int
            |""".s.stripMargin.tt

      listing(reordered) == baseline
    . assert(identity)

    test(m"adding a concrete method leaves other atoms unchanged"):
      val extended = Text(fixture.s.replace("def concrete: Int = 1",
          "def concrete: Int = 1\n  def added: Int = 2").nn)

      val grown = listing(extended).toMap
      val before = baseline.toMap
      val overlap = before.keySet.intersect(grown.keySet)

      // Every atom other than the open template (whose abstract list is unchanged, but whose
      // member `added` is new) must be byte-identical.
      overlap.forall { key => before(key) == grown(key) } && grown.size == before.size + 1
    . assert(identity)

    test(m"adding an abstract member changes the open template's atom"):
      val extended = Text(fixture.s.replace("def abstractOne: Int",
          "def abstractOne: Int\n  def abstractTwo: Int").nn)

      val grown = listing(extended).toMap
      grown(t"fixture.Openish") != baseline.toMap.apply(t"fixture.Openish")
    . assert(identity)

    test(m"an inline body change is isolated to the replaceable atom"):
      val changed = Text(fixture.s.replace("inline def double(n: Int): Int = n * 2",
          "inline def double(n: Int): Int = n + n").nn)

      val grown = listing(changed).toMap
      val before = baseline.toMap
      val inlineKey = before.keySet.find(_.s.endsWith("[inline]")).get

      before.keySet == grown.keySet
      && before(inlineKey) != grown(inlineKey)
      && before.keySet.filter(_ != inlineKey).forall { key => before(key) == grown(key) }
    . assert(identity)

    test(m"an import inside an inline body is transparent"):
      val plain: Text =
        t"""|package lexical
            |
            |inline def compute(a: Int): Int =
            |  val b = a + 1
            |  b*2
            |""".s.stripMargin.tt

      val imported: Text =
        t"""|package lexical
            |
            |inline def compute(a: Int): Int =
            |  import scala.math.*
            |  val b = a + 1
            |  b*2
            |""".s.stripMargin.tt

      listing(plain).toMap == listing(imported).toMap
    . assert(identity)

    test(m"an inline body references what it splices"):
      val source: Text =
        t"""|package refs
            |
            |def helper(n: Int): Int = n + 1
            |inline def outer(n: Int): Int = helper(n) * 2
            |inline def nested(n: Int): Int = outer(n) + 1
            |""".s.stripMargin.tt

      val atoms = atomize(source)

      def refs(prefix: String): scala.collection.immutable.Set[String] =
        atoms
        . find { atom => atom.key.s.startsWith(prefix) && atom.key.s.endsWith("[inline]") }
        . map:
            _.references.map:
              case ScalaReference.Own(key)     => s"own:$key"
              case ScalaReference.Foreign(key) => s"foreign:$key"
            . stdlib.toSet

        . getOrElse(scala.collection.immutable.Set[String]())

      val outerRefs = refs("refs.outer(")
      val nestedRefs = refs("refs.nested(")

      (outerRefs.exists(_.startsWith("own:refs.helper(")),
       outerRefs.exists(_.startsWith("foreign:")),
       nestedRefs.exists { ref => ref.startsWith("own:refs.outer(") && ref.endsWith("[inline]") })
    . assert(_ == (true, true, true))

    // The compiler-free atomizer must produce exactly what the compiler-driven oracle produces:
    // every key, class, encoding and reference list, over each fixture the suite uses.
    val differentialFixtures: scala.List[(String, Text)] = scala.List(
      "fixture" -> fixture,
      "qualified-private" -> t"""|package fixture
          |
          |class Scoped:
          |  private[fixture] def limited: Int = 0
          |  private def hidden: Int = 0
          |""".s.stripMargin.tt,
      "export forwarder" -> t"""|package fixture
          |
          |object Impl:
          |  def value: Int = 3
          |
          |object Front:
          |  export Impl.value
          |""".s.stripMargin.tt,
      "inline references" -> t"""|package refs
          |
          |def helper(n: Int): Int = n + 1
          |inline def outer(n: Int): Int = helper(n) * 2
          |inline def nested(n: Int): Int = outer(n) + 1
          |""".s.stripMargin.tt,
      "typeclasses and refinements" -> t"""|package shapes
          |
          |trait Show:
          |  type Self
          |  def show(value: Self): String
          |
          |object Show:
          |  given int: Show { type Self = Int } = new Show:
          |    type Self = Int
          |    def show(value: Int): String = value.toString
          |
          |enum Colour:
          |  case Red, Green
          |
          |class Box[+element](val value: element):
          |  def map[result](lambda: element => result): Box[result] = Box(lambda(value))
          |
          |inline def render[value](value: value)(using show: Show { type Self = value }): String =
          |  show.show(value)
          |
          |def first(values: Array[Int] | Null): Int = 0
          |""".s.stripMargin.tt,
      "members through an intersection bound" -> intersectionFixture,
      "an application of a bounded higher-kinded type" -> higherKindedFixture,
      "a refinement member of an opaque type" -> opaqueFixture,
      "a Java method taking objects" -> javaObjectFixture,
      "a throw in an inline body" -> throwFixture,
      "local classes in an inline body" -> localClassFixture,
      "a selection on an element of a tuple" -> matchTypeFixture,
      "a class nested in a nested Java class" -> nestedJavaFixture,
      "overloads told apart by their target names" -> targetNameFixture)

    differentialFixtures.foreach: (name, source) =>
      test(m"the compiler-free atomizer agrees with the compiler oracle: $name"):
        val ours = fullListing(source)
        val theirs = oracleListing(source)
        ours.zip(theirs).find(_ != _).map(Universal.toString(_).take(600)).getOrElse(s"${ours.length}/${theirs.length}")
      . assert(_ == s"${oracleListing(source).length}/${oracleListing(source).length}")

    // The atom of the inline body of `name` in a fixture, in hexadecimal, and a name as it
    // would appear in one.
    def inlineBody(source: Text, name: String): String =
      atomize(source)
      . find { atom => atom.key.s.contains(name) && atom.key.s.endsWith("[inline]") }
      . map(_.encoding.serialize[Hex].s)
      . getOrElse("")

    def spelled(name: String): String =
      java.util.HexFormat.of().nn.formatHex(name.getBytes("UTF-8")).nn

    test(m"a throw is the application of the compiler's own method"):
      val atoms = atomize(throwFixture)

      atoms.find(_.key.s.endsWith("[inline]")).exists: atom =>
        atom.references.exists:
          case ScalaReference.Foreign(key) =>
            key.s == "<special-ops>.throw(java.lang.Throwable)scala.Nothing"

          case _ => false
    . assert(identity)

    test(m"a Java method's object parameters name the compiler's alias"):
      inlineBody(javaObjectFixture, "herald").contains(spelled("<special-ops>.<FromJavaObject>"))
    . assert(identity)

    test(m"a local class is copied with the inline body it is in"):
      val body = inlineBody(localClassFixture, "jaques")
      (body.contains(spelled("arden.Forester")), body.contains(spelled("$anon")))
    . assert(_ == (true, true))

    test(m"a change inside a local class changes the inline body's atom"):
      val changed = Text(localClassFixture.s.replace("deer + herd", "deer - herd").nn)
      val before = listing(localClassFixture).toMap
      val after = listing(changed).toMap
      val differing = before.keySet.filter { key => before(key) != after(key) }
      val bodies = differing.forall(_.s.endsWith("[inline]"))
      before.keySet == after.keySet && bodies && differing.size == 1
    . assert(identity)

    test(m"a selection on a tuple's element names the element's member"):
      inlineBody(matchTypeFixture, "suitor").contains(spelled("scala.Long.unary_-"))
    . assert(identity)

    test(m"overloads which erase alike are keyed by their target names"):
      listing(targetNameFixture).map(_(0).s).filter(_.startsWith("agincourt.Harry.")).filter: key =>
        key.contains("rally") || key.contains("breach")
    . assert(_ == scala.List(
        "agincourt.Harry.breach(scala.Int)scala.Int",
        "agincourt.Harry.rally(scala.collection.immutable.List)scala.Int",
        "agincourt.Harry.rally[rallyArchers](scala.collection.immutable.List)scala.Int"))

    test(m"a reference to an overload names the one it was resolved to"):
      val atoms = atomize(targetNameFixture)
      val plain = "agincourt.Harry.rally(scala.collection.immutable.List)scala.Int"
      val archers = "agincourt.Harry.rally[rallyArchers](scala.collection.immutable.List)scala.Int"

      def refers(name: String, key: String): Boolean =
        atoms.find { atom => atom.key.s.startsWith(s"agincourt.$name(") && atom.replaceable }
        . exists:
            _.references.exists:
              case ScalaReference.Own(own) => own.s == key
              case _                       => false

      (refers("onceMore", plain), refers("onceMore", archers), refers("untoTheBreach", plain),
       refers("untoTheBreach", archers))
    . assert(_ == (true, false, false, true))

    test(m"a selection on a value of an opaque refinement has no symbol"):
      listing(opaqueFixture).exists(_(0).s.startsWith("elsinore.avenge("))
    . assert(identity)

    // Under capture checking, `[suitor] => suitor -> String` is pickled as a polymorphic function
    // whose `apply` takes a type parameter alone and returns a `Function1`, which is what the
    // whole erases to.
    test(m"a polymorphic function of a pure function erases to the function"):
      val source: Text =
        t"""|package padua
            |
            |import language.experimental.captureChecking
            |
            |def tame(katherina: [suitor] => suitor -> String): Int = 1
            |def woo(bianca: [suitor] => (lucentio: suitor) => String): Int = 1
            |""".s.stripMargin.tt

      val keys = listing(source).map(_(0).s)
      val oracle = oracleListing(source).map(_(0).s)

      (keys.filter(_.contains("padua.tame(")), keys.filter(_.contains("padua.woo(")), keys == oracle)
    . assert(_ == (scala.List("padua.tame(scala.Function1)scala.Int"),
        scala.List("padua.woo(scala.Function1)scala.Int"), true))

    test(m"adding a sealed child changes the sealed template's atom"):
      val extended = Text(fixture.s.replace("object Beta extends Choice",
          "object Beta extends Choice\ncase class Gamma(y: Int) extends Choice").nn)

      val grown = listing(extended).toMap
      grown(t"fixture.Choice") != baseline.toMap.apply(t"fixture.Choice")
    . assert(identity)

    // A corpus soak: the build's own compiled output for a foundational module, atomized twice.
    // Skipped when the build output is not present (e.g. a partial checkout). Found in the
    // checkout the suite was built in, not the working directory: under fume the suite runs in a
    // daemon whose working directory is `/`.
    val corpus = Paths.get(Workspace.root, "out", "vacuous", "core", "compile.dest", "classes").nn

    if Files.isDirectory(corpus) then
      val corpusTasty = Files.walk(corpus).nn.iterator.nn.asScala.to(scala.List)
        . filter { path => Universal.toString(path).endsWith(".tasty") }
        . map { path => Text(Universal.toString(path)) }

      // The module's dependencies are resolved from the build's own output, which carries every
      // library the corpus module refers to.
      val outputs = Files.walk(Paths.get(Workspace.root, "out").nn, 4).nn.iterator.nn.asScala.to(scala.List)
        . filter { path => path.endsWith("compile.dest/classes") && Files.isDirectory(path) }
        . filter { path => !Universal.toString(path).contains("/test/") }
        . map { path => Text(Universal.toString(path)) }

      val corpusClasspath = List.from((outputs ++ libraryPaths))

      test(m"a real module's TASTy atomizes without vocabulary gaps"):
        Inspection.atomize(List.from(corpusTasty), corpusClasspath).size
      . assert(_ > 0)

      test(m"a real module's atomization is deterministic"):
        def once(): scala.List[(Text, Text)] =
          Inspection.atomize(List.from(corpusTasty), corpusClasspath).stdlib
          . map { atom => (atom.key, atom.encoding.serialize[Hex]) }
          . sortBy(_(0).s)

        once() == once()
      . assert(identity)
