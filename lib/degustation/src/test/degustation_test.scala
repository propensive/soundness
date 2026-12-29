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

    // The fixtures below are compiled under capture checking, each for one way in which the
    // reader once disagreed with the compiler over real modules.
    //
    // A match type as a method's result: its scrutinee is an intersection (so it reduces by any
    // part), and the whole has a capture set; and a result which is an opaque type applied to
    // `Unit`, whose signature names `BoxedUnit`.
    val matchResultFixture: Text =
      t"""|package verona
          |
          |import language.experimental.captureChecking
          |
          |trait Hazard
          |trait Cancellable
          |trait Monitor extends caps.SharedCapability
          |
          |trait Task[+result]:
          |  type Error
          |
          |class Emit[error]
          |
          |infix type emits[left, error <: Hazard] = left match
          |  case Task[?] => left { type Error <: error }
          |  case _       => Emit[error] ?=> left
          |
          |opaque type Relenting[+result] <: result = result
          |
          |class Romeo[value]:
          |  def duel(using monitor: Monitor^): ((Task[value] & Cancellable) emits Hazard)^{monitor} =
          |    ???
          |  def woo(juliet: Int): (Task[value] & Cancellable) emits Hazard = ???
          |  def wed(juliet: Int): Int emits Hazard = ???
          |  def flee(): Relenting[Unit] = ???
          |""".s.stripMargin.tt

    // A result named through a type member of a parameter: an alias inherited from a class with
    // type parameters is seen from the parameter's class.
    val seenFromFixture: Text =
      t"""|package agincourt
          |
          |import language.experimental.captureChecking
          |
          |trait Crown[house]:
          |  type Result = house
          |  type Heirs = List[house]
          |
          |trait Realm:
          |  type Result
          |
          |class Lancaster extends Crown[Int]
          |class York[rose] extends Crown[Array[rose]]
          |
          |object Realm:
          |  given france: (Realm { type Result = String }) = ???
          |
          |def reign(lancaster: Lancaster)(years: lancaster.Result): lancaster.Result = years
          |def usurp(york: York[Int])(years: york.Result): york.Heirs = Nil
          |def claim(using realm: Realm)(years: Int): realm.Result = ???
          |inline def crowned(lancaster: Lancaster): lancaster.Result = reign(lancaster)(1)
          |""".s.stripMargin.tt

    // `MethodType.resultType` dealiases false dependencies — a type which depends on a parameter
    // only as the prefix of an alias — but only a mapped method type has had it read: one nested
    // in another clause, or in a member checked for private leaks.
    val falseDependencyFixture: Text =
      t"""|package verona
          |
          |trait Almanac:
          |  type Annual = Int
          |  type Lunar
          |  type Reign[value] = List[value]
          |  type Season = Lunar
          |  def annual: Annual
          |
          |object Chronicle:
          |  extension (play: String)
          |    def year(using almanac: Almanac): almanac.Annual = almanac.annual
          |  def single(almanac: Almanac): almanac.Annual = almanac.annual
          |  private def hidden(almanac: Almanac): almanac.Annual = almanac.annual
          |  def curried(almanac: Almanac)(act: Int): almanac.Annual = almanac.annual
          |  def later(almanac: Almanac)(act: almanac.Annual): almanac.Annual = act
          |  def mixed(almanac: Almanac)(act: almanac.Lunar): almanac.Annual = almanac.annual
          |  def empty()(almanac: Almanac): almanac.Annual = almanac.annual
          |  def generic[scene](almanac: Almanac): almanac.Annual = almanac.annual
          |  def reign(almanac: Almanac)(act: Int): almanac.Reign[String] = Nil
          |  def season(almanac: Almanac)(act: Int): Option[almanac.Season] = None
          |  def local(act: Int): Int =
          |    def inner(almanac: Almanac): almanac.Annual = almanac.annual
          |    def nested(scene: Int)(almanac: Almanac): almanac.Annual = almanac.annual
          |    act
          |
          |extension (play: String)
          |  def toplevel(using almanac: Almanac): almanac.Annual = almanac.annual
          |def lone(almanac: Almanac): almanac.Annual = almanac.annual
          |private def secret(almanac: Almanac): almanac.Annual = almanac.annual
          |
          |class Folio[leaf]:
          |  type Leaf = leaf
          |
          |def wild(folio: Folio[?])(act: Int): Option[folio.Leaf] = None
          |def bound(folio: Folio[Int])(act: Int): Option[folio.Leaf] = None
          |""".s.stripMargin.tt

    // Polymorphic functions whose `apply` takes term parameters, which erase by arity.
    val polymorphicFunctionFixture: Text =
      t"""|package padua
          |
          |import language.experimental.captureChecking
          |
          |def tame(katherina: [suitor] => suitor -> String): Int = 1
          |def woo(bianca: [suitor] => (lucentio: suitor) => String): Int = 1
          |inline def catalog[key](key: key)[value](inline lambda: [field] => (field: field) -> value)
          |:   Int =
          |  1
          |def dowry(baptista: [suitor] => (lucentio: suitor, hortensio: Int) -> suitor): Int = 1
          |def court(gremio: [suitor] => () -> suitor): Int = 1
          |""".s.stripMargin.tt

    // Constructor proxies, the companions of type aliases and of exported classes, and the
    // companions of context-bound type members are made by the compiler as it reads, and which of
    // them exist depends on what it has read; no atom is made for any.
    val phantomFixture: Text =
      t"""|package illyria
          |
          |import language.experimental.captureChecking
          |import language.experimental.modularity
          |
          |trait Disguise:
          |  type Self
          |
          |class Viola(val name: String)
          |case class Orsino(court: Int)
          |
          |object Household:
          |  class Olivia(val veil: Boolean)
          |  type Countess = Olivia
          |  type Steward[rank] = List[rank]
          |
          |object Shore:
          |  export Household.Olivia
          |  export Household.Countess
          |
          |type Cesario = Viola
          |
          |trait Voyage:
          |  type Twin: Disguise
          |  def wreck[twin: Disguise](twin: twin): Int
          |
          |inline def arrive(): Viola = Viola("Cesario")
          |inline def mourn(): Shore.Olivia = Shore.Olivia(true)
          |inline def serve(): Cesario = new Cesario("Cesario")
          |""".s.stripMargin.tt

    // Java as the compiler spells it: a generic class's constructor counts its type parameters, a
    // nested class is named through its outer class's statics, and a class constant is encoded
    // by its type.
    val javaSpellingFixture: Text =
      t"""|package athens
          |
          |import language.experimental.captureChecking
          |
          |class Wood:
          |  class Bower
          |
          |inline def lovers(): java.util.ArrayList[String] = new java.util.ArrayList[String](4)
          |inline def potion(): java.util.concurrent.atomic.AtomicReference[String] =
          |  new java.util.concurrent.atomic.AtomicReference[String]("idleness")
          |inline def mechanicals(): java.lang.Thread.Builder.OfVirtual =
          |  java.lang.Thread.ofVirtual().nn
          |inline def entry(): Class[?] = classOf[java.util.Map.Entry[?, ?]]
          |inline def bower(): Class[?] = classOf[Wood#Bower]
          |inline def changeling(): Class[?] = classOf[Array[String]]
          |""".s.stripMargin.tt

    // Arrays of unions and intersections: generic, and so `Object`, unless every part is a
    // reference type.
    val unionArrayFixture: Text =
      t"""|package elsinore
          |
          |import language.experimental.captureChecking
          |
          |object Court:
          |  opaque type Player = Long | String | Array[Long]
          |  opaque type Ghost = String
          |  def players: Array[Player] = ???
          |  def ghosts: Array[Ghost] = ???
          |
          |def troupe: Array[Court.Player] = ???
          |def spirits: Array[Court.Ghost] = ???
          |def gravediggers: Array[Int | String] = ???
          |def courtiers: Array[String | Null] = ???
          |def soldiers[rank]: Array[rank | Null] = ???
          |def sentries[rank <: AnyRef]: Array[rank | String] = ???
          |def watch[rank <: String]: Array[rank & Comparable[String]] = ???
          |""".s.stripMargin.tt

    // Capture sets on parameters, results, values and functions, and a capture-set parameter.
    val captureFixture: Text =
      t"""|package inverness
          |
          |import language.experimental.captureChecking
          |
          |class Dagger extends caps.SharedCapability
          |class Scroll
          |trait Prophecy[+fate]:
          |  def map[fate2](lambda: fate => fate2): Prophecy[fate2]^{this, lambda}
          |
          |class Macbeth(val dagger: Dagger^):
          |  def strike(duncan: Scroll^): Scroll^{duncan} = duncan
          |  def plot(witches: Int => Int): (Int -> Int)^{witches} = ???
          |  def wait(banquo: => Int): Int = 1
          |  def crown(lady: Scroll^{dagger}): Scroll^{lady} = lady
          |  val omen: Scroll^{dagger} = Scroll()
          |  def reign[cap^](fleance: Scroll^{cap}): Scroll^{cap} = fleance
          |  inline def haunt(ghost: Scroll^): Scroll^{ghost} = strike(ghost)
          |""".s.stripMargin.tt

    // The same definitions with every capture set removed.
    val uncapturedFixture: Text =
      t"""|package inverness
          |
          |import language.experimental.captureChecking
          |
          |class Dagger extends caps.SharedCapability
          |class Scroll
          |trait Prophecy[+fate]:
          |  def map[fate2](lambda: fate => fate2): Prophecy[fate2]
          |
          |class Macbeth(val dagger: Dagger):
          |  def strike(duncan: Scroll): Scroll = duncan
          |  def plot(witches: Int => Int): Int -> Int = ???
          |  def wait(banquo: => Int): Int = 1
          |  def crown(lady: Scroll): Scroll = lady
          |  val omen: Scroll = Scroll()
          |  def reign[cap^](fleance: Scroll): Scroll = fleance
          |  inline def haunt(ghost: Scroll): Scroll = strike(ghost)
          |""".s.stripMargin.tt

    // A member selected on an application which is no path — the instance an inline accessor
    // takes from the context, a constructor call, a method's result — has its type as seen from
    // the application's type: the alias a refinement gives a type member, a subclass's alias of
    // it, or the bound a subtrait narrows it to.
    val applicationPrefixFixture: Text =
      t"""|package messina
          |
          |import language.experimental.captureChecking
          |
          |trait Herald:
          |  type Self
          |  type Form
          |  def proclaim(news: Self): Form
          |  def repeat(news: Self): Form = proclaim(news)
          |
          |infix type in[herald, form] = herald { type Form = form }
          |
          |case class Scroll(lines: List[String])
          |
          |object Seals:
          |  opaque type Sealed[+subject, seal] = subject
          |
          |  extension [subject, seal](sealing: Sealed[subject, seal]) inline def apply(): subject =
          |    sealing.asInstanceOf[subject]
          |
          |infix type aka[subject, seal] = Seals.Sealed[subject, seal]
          |
          |inline def contextual[herald](using herald: herald aka "contextual"): herald = herald()
          |
          |inline def announce[news](news: news)
          |  ( using ((Herald in Scroll) { type Self = news }) aka "contextual" )
          |:   List[String] =
          |  contextual.proclaim(news).lines
          |
          |class Dogberry extends Herald:
          |  type Self = String
          |  type Form = Scroll
          |  def proclaim(news: String): Scroll = Scroll(List(news))
          |
          |trait Verges extends Herald:
          |  type Form <: Scroll
          |
          |def watch(): (Herald in Scroll) { type Self = String } = Dogberry()
          |def partner(): Verges { type Self = String } = ???
          |
          |inline def constable(news: String): List[String] = Dogberry().repeat(news).lines
          |inline def nightly(news: String): List[String] = watch().proclaim(news).lines
          |inline def headborough(news: String): List[String] = partner().proclaim(news).lines
          |""".s.stripMargin.tt

    // What a context function yields when it is applied is its last type argument: a plain
    // `Truce ?=> Herald` is an application of `ContextFunction1`, a class the compiler makes up,
    // and a dependent one refines its `apply`.
    val contextFunctionFixture: Text =
      t"""|package agincourt
          |
          |import language.experimental.captureChecking
          |import scala.compiletime.summonInline
          |
          |trait Herald:
          |  type Self
          |  def title: String
          |
          |class Truce extends caps.SharedCapability
          |
          |inline def parley[envoy](treaty: Truce ?=> (Herald { type Self = envoy }))(using Truce)
          |:   String =
          |  treaty.title
          |
          |inline def embassy[envoy](using truce: Truce): String =
          |  summonInline[(truce: Truce) ?=> (Herald { type Self = envoy })^{truce}].title
          |""".s.stripMargin.tt

    // An exported class is an alias, `[linen] =>> Basket[linen]`, and constructing one through
    // it — with `new` or without — makes an instance of the class it applies.
    val exportedConstructorFixture: Text =
      t"""|import language.experimental.captureChecking
          |
          |package windsor:
          |  class Basket[linen](val load: linen):
          |    def heavy: Boolean = true
          |
          |package datchet:
          |  export windsor.Basket
          |
          |package thames:
          |  import datchet.*
          |
          |  inline def carried: Boolean = Basket[Int](1).heavy
          |  inline def ducked: Boolean = new Basket[Int](1).heavy
          |""".s.stripMargin.tt

    // The top-level definitions of `fixture.scala` in `philippi` are carried by
    // `philippi.fixture$package$`, whose classfile has the name a `package$` nested in a class
    // `philippi.fixture` would have; there is a package of that name, with no package object,
    // and the type exported from it is not the export.
    val carrierFixture: Text =
      t"""|import language.experimental.captureChecking
          |
          |package philippi.fixture:
          |  opaque infix type against[+host, -foe] = host
          |
          |package philippi:
          |  export philippi.fixture.against
          |
          |  def brutus: Int against String = ???
          |  inline def cassius: Int against String = brutus
          |""".s.stripMargin.tt

    // An `abstract override` member is not abstract, and the accessor an inline method needs for
    // a private member is named after the member.
    val accessorFixture: Text =
      t"""|package bohemia
          |
          |import language.experimental.captureChecking
          |
          |trait Shepherd:
          |  def tend(flock: Int): Int
          |
          |trait Clown extends Shepherd:
          |  abstract override def tend(flock: Int): Int = super.tend(flock) + 1
          |
          |object Sheepfold:
          |  private def fleece: Int = 1
          |  private val crook: Int = 2
          |  inline def shear: Int = fleece + crook
          |
          |  class Perdita:
          |    private def flowers: Int = 3
          |    inline def garland: Int = flowers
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
      "overloads told apart by their target names" -> targetNameFixture,
      "a match type as a result" -> matchResultFixture,
      "a result named through a type member" -> seenFromFixture,
      "false dependencies on a parameter" -> falseDependencyFixture,
      "polymorphic functions of term parameters" -> polymorphicFunctionFixture,
      "symbols the compiler makes on reading" -> phantomFixture,
      "Java generics, nesting and class constants" -> javaSpellingFixture,
      "arrays of unions" -> unionArrayFixture,
      "capture sets" -> captureFixture,
      "accessors and abstract overrides" -> accessorFixture,
      "members selected on an application" -> applicationPrefixFixture,
      "what a context function yields" -> contextFunctionFixture,
      "a class constructed through its export" -> exportedConstructorFixture,
      "a carrier named as a package is" -> carrierFixture)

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

    // Whether the inline body of `name` in a fixture refers to the member with the key `key`.
    def refersTo(source: Text, name: String, key: String): Boolean =
      atomize(source).find { atom => atom.key.s.contains(name) && atom.replaceable }.exists:
        _.references.exists:
          case ScalaReference.Own(own) => own.s == key
          case _                       => false

    // `contextual.proclaim(news)` is a `Scroll` because the instance in context refines `Form`
    // to one, so the `lines` selected on it is `Scroll`'s; and so it is on a constructor's
    // application, a method's result, and a result whose `Form` is only bounded by `Scroll`.
    test(m"a selection on an application's member names the member's class"):
      val lines = "messina.Scroll.lines()"
      val bodies = scala.List("announce(", "constable(", "nightly(", "headborough(")
      bodies.map(refersTo(applicationPrefixFixture, _, lines))
    . assert(_ == scala.List(true, true, true, true))

    test(m"a selection on what a context function yields names its class"):
      val title = "agincourt.Herald.title()"
      scala.List("parley(", "embassy(").map(refersTo(contextFunctionFixture, _, title))
    . assert(_ == scala.List(true, true))

    test(m"a selection on an exported class's instance names the class"):
      val heavy = "windsor.Basket.heavy()"
      scala.List("carried(", "ducked(").map(refersTo(exportedConstructorFixture, _, heavy))
    . assert(_ == scala.List(true, true))

    // The export is an alias of the opaque type, which nothing reduces further; taken for the
    // type it exports, it would be an alias of itself.
    test(m"a type exported from a package named as a carrier is atomized"):
      listing(carrierFixture).map(_(0).s).filter(_.startsWith("philippi.cassius"))
    . assert(_ == scala.List("philippi.cassius()", "philippi.cassius()[inline]"))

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

    // An atom is the same whatever capture sets its types carry: the reader and the compiler
    // each leave every `retains` annotation out, so neither depends on how far the other has
    // taken capture checking.
    test(m"a capture set leaves no trace in an atom"):
      listing(captureFixture) == listing(uncapturedFixture)
    . assert(identity)

    test(m"no atom is made for a symbol the compiler makes on reading"):
      val phantoms = scala.List("illyria.Viola$", "illyria.Cesario$", "illyria.Shore$.Olivia$",
          "illyria.Household$.Countess$", "illyria.Voyage.Twin$", "illyria.Viola(")

      listing(phantomFixture).map(_(0).s).filter { key => phantoms.exists(key.startsWith(_)) }
    . assert(_ == scala.List())

    test(m"a false dependency is dealiased only in a mapped method type"):
      val keys = listing(falseDependencyFixture).map(_(0).s)

      (keys.contains("verona.Chronicle$.curried(verona.Almanac,scala.Int)scala.Int"),
          keys.contains("verona.Chronicle$.mixed(verona.Almanac,java.lang.Object)scala.Int"))
    . assert(_ == (true, true))

    test(m"a Java nested class is spelled through its outer class's statics"):
      val builder = "java.lang.Thread$.ofVirtual()java.lang.Thread$.Builder$.OfVirtual"

      fullListing(javaSpellingFixture)
      . find { entry => entry(0).s.startsWith("athens.mechanicals()") && entry(1) }
      . map(_(3).exists(_.s == s"Foreign($builder)"))
      . getOrElse(false)
    . assert(identity)

    test(m"adding a sealed child changes the sealed template's atom"):
      val extended = Text(fixture.s.replace("object Beta extends Choice",
          "object Beta extends Choice\ncase class Gamma(y: Int) extends Choice").nn)

      val grown = listing(extended).toMap
      grown(t"fixture.Choice") != baseline.toMap.apply(t"fixture.Choice")
    . assert(identity)

    // Every way a method's erased signature and its JVM descriptor are written, and every way
    // the two differ.
    val descriptorFixture: Text =
      t"""|package verona
          |
          |import scala.annotation.targetName
          |
          |class Dagger(val edge: Int) extends AnyVal:
          |  def keen(other: Dagger): Boolean = edge > other.edge
          |
          |trait Oath
          |
          |trait House:
          |  def heir: String
          |  def feud(rival: House): Int = 1
          |  private def grudge: Int = 2
          |
          |class Feud[house <: House](val romeo: house, count: Int):
          |  def this(romeo: house) = this(romeo, 0)
          |  def first[kin](cousin: kin): kin = cousin
          |  def bound(heir: house): house = heir
          |  def ranks(swords: Array[Int]): Array[String] = Array()
          |  def muster[kin](cousins: Array[kin]): Array[kin] = cousins
          |  def draw(dagger: Dagger): Dagger = dagger
          |  def swear(using Oath): Unit = ()
          |  def sworn: Oath ?=> Int = 3
          |  def twice(vows: Int): Oath ?=> House ?=> Int = 4
          |  def vow(word: String): Feud.Sworn[Int] = 5
          |  def banish(): Nothing = throw Exception()
          |  def brawl(blows: Int*): Int = blows.sum
          |  def tarry(night: => Int): Int = night
          |  def silence(unit: Unit): Unit = unit
          |  def +(other: Int): Int = other
          |  @targetName("rallyArchers") def rally(archers: List[Int]): Int = 1
          |  def rally(pikes: List[String]): Int = 2
          |  private def secret(key: Long, odds: Double): Char = 'x'
          |  inline def swift: Int = 1
          |  val banner: Unit = ()
          |
          |  class Duel:
          |    def strike(blow: Int): Boolean = true
          |
          |object Feud:
          |  type Sworn[result] = Oath ?=> result
          |  def apply(heir: String): Int = 1
          |
          |  class Truce(val days: Int):
          |    def hold(truce: Truce): Truce = truce
          |
          |  object Tomb:
          |    def rest: Unit = ()
          |
          |abstract class Prince:
          |  def decree(city: String): Oath ?=> Int
          |
          |def exile(city: String): Feud.Truce = Feud.Truce(1)
          |extension (blade: Int) def parry(guard: Int): Int = blade + guard
          |
          |enum Faction:
          |  case Montague, Capulet
          |  def allied(other: Faction): Boolean = this == other
          |""".s.stripMargin.tt

    // Every method of every class file under a directory: its class, its name, its descriptor.
    def emittedIn(root: java.nio.file.Path): List[(Text, Text, Text)] =
      val files = Files.walk(root).nn.iterator.nn.asScala.to(scala.List)
        . map { path => Text(Universal.toString(path)) }
        . filter(_.s.endsWith(".class"))

      List.from(files).bind: file =>
        val classfile = Classfile(file.as[soundness.Path on Local].read[Data])
        classfile.methods.map { method => (classfile.name, method.name, method.descriptor) }

    // The rows of a table which no class file has: a private method which another class
    // reaches is renamed `Class$$name` by the compiler, and is taken to be there.
    def missing(table: List[ScalaMethod], emitted: List[(Text, Text, Text)]): List[Text] =
      table.filter: method =>
        !emitted.exists: (owner, name, descriptor) =>
          owner == method.owner && descriptor == method.descriptor
          && (name == method.name || name.s.endsWith("$$" + method.name.s))
      . map { method => t"${method.owner}.${method.name}${method.descriptor}" }

    // The table of the fixture's methods, and what the compiler made of the fixture.
    lazy val (table, compiled) =
      compileWith(descriptorFixture, classpath, libraryPaths, false): (tastyFiles, classpath0) =>
        val root: Text = classpath0 match
          case first :: _ => first
          case _          => t""

        (Inspection.methods(tastyFiles, classpath0), emittedIn(Paths.get(root.s).nn))

    def row(owner: Text, name: Text): List[(Text, Text)] =
      table.filter { method => method.owner == owner && method.name == name }
      . map { method => (method.descriptor, method.signature) }

    test(m"every method of the table is in its class file with that descriptor"):
      missing(table, compiled)
    . assert(_ == List())

    test(m"the table has a row for a private method, and none for an inline one"):
      (row(t"verona.Feud", t"secret").map(_(0)), row(t"verona.Feud", t"swift"))
    . assert(_ == (List(t"(JD)C"), List()))

    test(m"a method of the table has the key its atom has"):
      val keys = atomize(descriptorFixture).map(_.key)
      // The private methods, the programmer's and the compiler's, have keys and no atoms.
      val hidden = List(t"secret", t"grudge", t"writeReplace", t"$$new")

      table.filter { method => !hidden.has(method.name) && !keys.contains(method.key) }
      . map(_.key)
    . assert(_ == List())

    test(m"a method's atom has its erased signature as a field"):
      atomize(descriptorFixture)
      . filter(_.key.s.startsWith("verona.Feud.rally"))
      . map { atom => atom.signature.or(t"") }
      . sortBy(_.s)
    . assert(_ == scala.List(
        t"(scala.collection.immutable.List)scala.Int",
        t"[rallyArchers](scala.collection.immutable.List)scala.Int"))

    test(m"an atom's signature is what follows the method's name in its key"):
      atomize(descriptorFixture).filter(_.signature.present).filter: atom =>
        !atom.key.s.stripSuffix("[inline]").endsWith(atom.signature.or(t"").s)
      . map(_.key.s)
    . assert(_ == scala.Nil)

    test(m"a value's atom and a class's have no signature"):
      atomize(descriptorFixture)
      . filter { atom => atom.key.s == "verona.Feud" || atom.key.s == "verona.Feud.banner()" }
      . map(_.signature.present)
    . assert(_ == scala.List(false, false))

    test(m"a type parameter is counted in a signature and absent from a descriptor"):
      row(t"verona.Feud", t"first")
    . assert(_ == List(
        (t"(Ljava/lang/Object;)Ljava/lang/Object;", t"(1,java.lang.Object)java.lang.Object")))

    test(m"a bounded type parameter erases to its bound"):
      row(t"verona.Feud", t"bound")
    . assert(_ == List((t"(Lverona/House;)Lverona/House;", t"(verona.House)verona.House")))

    test(m"an array is written by its element"):
      row(t"verona.Feud", t"ranks")
    . assert(_ == List((t"([I)[Ljava/lang/String;", t"(scala.Int[])java.lang.String[]")))

    test(m"an array of a type parameter is an object"):
      row(t"verona.Feud", t"muster")
    . assert(_ == List(
        (t"(Ljava/lang/Object;)Ljava/lang/Object;", t"(1,java.lang.Object)java.lang.Object")))

    test(m"a value class is the value it wraps"):
      row(t"verona.Feud", t"draw")
    . assert(_ == List((t"(I)I", t"(scala.Int)scala.Int")))

    test(m"a context function's parameters join the method's in a descriptor alone"):
      row(t"verona.Feud", t"twice")
    . assert(_ == List((t"(ILverona/Oath;Lverona/House;)I", t"(scala.Int)scala.Function1")))

    test(m"a context function is seen through an alias"):
      row(t"verona.Feud", t"vow")
    . assert(_ == List(
        (t"(Ljava/lang/String;Lverona/Oath;)I", t"(java.lang.String)scala.Function1")))

    test(m"a method with no clause takes its context function's parameters"):
      row(t"verona.Feud", t"sworn")
    . assert(_ == List((t"(Lverona/Oath;)I", t"()")))

    test(m"an abstract method returns the context function"):
      row(t"verona.Prince", t"decree")
    . assert(_ == List(
        (t"(Ljava/lang/String;)Lscala/Function1;", t"(java.lang.String)scala.Function1")))

    test(m"a method is compiled under its target name"):
      row(t"verona.Feud", t"rallyArchers")
    . assert(_ == List(
        ( t"(Lscala/collection/immutable/List;)I",
          t"[rallyArchers](scala.collection.immutable.List)scala.Int" )))

    test(m"a constructor returns nothing, and its signature names its class"):
      val constructors = row(t"verona.Feud", t"<init>")

      ( constructors.size,
        constructors.has((t"(Lverona/House;)V", t"(1,verona.House)verona.Feud")),
        constructors.has((t"(Lverona/House;I)V", t"(1,verona.House,scala.Int)verona.Feud")) )
    . assert(_ == (2, true, true))

    test(m"a unit is boxed as a parameter and void as a result"):
      row(t"verona.Feud", t"silence")
    . assert(_ == List((t"(Lscala/runtime/BoxedUnit;)V", t"(scala.runtime.BoxedUnit)scala.Unit")))

    test(m"a method which returns nothing returns the class which stands for it"):
      row(t"verona.Feud", t"banish")
    . assert(_ == List((t"()Lscala/runtime/Nothing$$;", t"()scala.Nothing")))

    test(m"a repeated parameter is a sequence, and a by-name one a function"):
      (row(t"verona.Feud", t"brawl"), row(t"verona.Feud", t"tarry"))
    . assert(_ == (
        List((t"(Lscala/collection/immutable/Seq;)I", t"(scala.collection.immutable.Seq)scala.Int")),
        List((t"(Lscala/Function0;)I", t"(scala.Function0)scala.Int"))))

    test(m"an operator is compiled under its encoded name"):
      row(t"verona.Feud", t"$$plus").map(_(0))
    . assert(_ == List(t"(I)I"))

    test(m"a nested class is named by the class or the object it is in"):
      (row(t"verona.Feud$$Duel", t"strike"), row(t"verona.Feud$$Truce", t"hold"),
          row(t"verona.Feud$$Tomb$$", t"rest"))
    . assert(_ == (
        List((t"(I)Z", t"(scala.Int)scala.Boolean")),
        List((t"(Lverona/Feud$$Truce;)Lverona/Feud$$Truce;", t"(verona.Feud$$.Truce)verona.Feud$$.Truce")),
        List((t"()V", t"()"))))

    test(m"a top-level method is in the class which carries its file's"):
      table.filter(_.name == t"exile").map { method => (method.owner, method.key) }
    . assert(_ == List(
        (t"verona.fixture$$package$$", t"verona.exile(java.lang.String)verona.Feud$$.Truce")))

    test(m"the constructor of a class in a class takes the instance it is made in"):
      (row(t"verona.Feud$$Duel", t"<init>").map(_(0)), row(t"verona.Feud$$Truce", t"<init>").map(_(0)))
    . assert(_ == (List(t"(Lverona/Feud;)V"), List(t"(I)V")))

    test(m"a value's getter returns a boxed unit"):
      import classloaders.threadContextClassloader

      // The library is read from this suite's own classpath, and the fixture entered beside it.
      val library = new Universe.Source:
        def read(path: Text): Optional[Data] = threadContextClassloader.resource(path)
        def list(directory: Text): List[Text] = List()

      val descriptors: List[Text] =
        compileWith(descriptorFixture, classpath, libraryPaths, false): (tastyFiles, _) =>
          val universe = Universe(library)

          tastyFiles.filter(_.s.endsWith("/Feud.tasty")).bind: file =>
            val data = file.as[soundness.Path on Local].read[Data]
            val scope = universe.enter(t"verona/Feud.tasty", data)

            scope.file.definitions.values.sweep:
              case value @ Pickled.Tree.ValDef(_, name, _, _, _) if name.text == t"banner" =>
                universe.erasure.descriptor(value, scope)

      descriptors.map: descriptor =>
        (descriptor, compiled.has((t"verona.Feud", t"banner", descriptor)))
    . assert(_ == List((t"()Lscala/runtime/BoxedUnit;", true)))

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

      test(m"a real module's methods are in its class files as the table has them"):
        missing(Inspection.methods(List.from(corpusTasty), corpusClasspath), emittedIn(corpus))
      . assert(_ == List())

      test(m"a real module's atomization is deterministic"):
        def once(): scala.List[(Text, Text)] =
          Inspection.atomize(List.from(corpusTasty), corpusClasspath).stdlib
          . map { atom => (atom.key, atom.encoding.serialize[Hex]) }
          . sortBy(_(0).s)

        once() == once()
      . assert(identity)
